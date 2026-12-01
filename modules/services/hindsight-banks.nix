{
  curl,
  jq,
  writeShellApplication,
}:

writeShellApplication {
  name = "hindsight-banks";
  runtimeInputs = [
    curl
    jq
  ];
  text = ''
    shopt -s inherit_errexit

    if (( $# != 3 )); then
      echo "usage: hindsight-banks <api-url> <api-key-file> <banks-json>" >&2
      exit 2
    fi

    api_url=''${1%/}
    api_key=$(<"$2")
    banks_json=$3

    manual_trigger='{"trigger":{"refresh_after_consolidation":false,"refresh_cron":null,"full_refresh_cron":null}}'

    uri() {
      jq -rn --arg value "$1" '$value | @uri'
    }

    # Prints the response body; exits on any non-2xx status.
    request() {
      local method=$1 path=$2 body=''${3-} response status
      local data=()
      if [[ -n $body ]]; then
        data=(--header 'Content-Type: application/json' --data-binary "$body")
      fi
      response=$(curl --silent --show-error --max-time 60 \
        --header @<(printf 'Authorization: Bearer %s\n' "$api_key") \
        --request "$method" "''${data[@]}" \
        --write-out '\n%{http_code}' \
        "$api_url$path")
      status=''${response##*$'\n'}
      response=''${response%$'\n'*}
      if [[ $status != 2?? ]]; then
        printf '%s %s failed with HTTP %s: %s\n' "$method" "$path" "$status" "$response" >&2
        exit 1
      fi
      printf '%s\n' "$response"
    }

    # Prints every item of a paginated list endpoint, one JSON object per line.
    list_all() {
      local path=$1 field=$2 offset=0 page count total
      while true; do
        page=$(request GET "$path&limit=100&offset=$offset")
        jq -c --arg field "$field" '.[$field][]' <<<"$page"
        count=$(jq --arg field "$field" '.[$field] | length' <<<"$page")
        total=$(jq '.total' <<<"$page")
        offset=$((offset + count))
        if (( count == 0 || offset >= total )); then
          return
        fi
      done
    }

    bank_ids=$(jq -r 'keys[]' "$banks_json")
    while IFS= read -r bank_id; do
      [[ -n $bank_id ]] || continue
      body=$(jq -c --arg id "$bank_id" '{updates: .[$id]}' "$banks_json")
      request PATCH "/v1/default/banks/$(uri "$bank_id")/config" "$body" >/dev/null
      echo "bank $bank_id: config applied"
    done <<<"$bank_ids"

    banks=$(list_all "/v1/default/banks?" banks)
    server_bank_ids=$(jq -r '.bank_id' <<<"$banks")
    while IFS= read -r bank_id; do
      [[ -n $bank_id ]] || continue
      bank_path="/v1/default/banks/$(uri "$bank_id")"
      models=$(list_all "$bank_path/mental-models?detail=content" items)
      automatic=$(jq -r '
        select(.trigger | . != null and (
          .refresh_after_consolidation
          or .refresh_cron != null
          or .full_refresh_cron != null))
        | .id
      ' <<<"$models")
      while IFS= read -r model_id; do
        [[ -n $model_id ]] || continue
        request PATCH "$bank_path/mental-models/$(uri "$model_id")" "$manual_trigger" >/dev/null
        echo "bank $bank_id: mental model $model_id set to manual refresh"
      done <<<"$automatic"
    done <<<"$server_bank_ids"
  '';
}
