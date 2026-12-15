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

    list_items() {
      local path=$1 projection=$2 offset=0 page count total
      while true; do
        page=$(request GET "$path&limit=100&offset=$offset")
        jq -c ".items[] | $projection" <<<"$page"
        count=$(jq '.items | length' <<<"$page")
        total=$(jq '.total' <<<"$page")
        offset=$((offset + count))
        if (( count == 0 || offset >= total )); then
          return
        fi
      done
    }

    # Match the v1 template keys, but PATCH only declared differences. A
    # template import replaces trigger settings and queues refreshes on edits.
    reconcile() {
      local path=$1 key=$2 desired=$3 defaults=$4 changes change id payload
      changes=$(jq -sc --arg key "$key" --argjson desired "$desired" --argjson defaults "$defaults" '
        . as $items
        | $desired[] as $want
        | [$items[] | select(.[$key] == $want[$key])] as $matches
        | if ($matches | length) == 0 then {body: ($want + $defaults)}
          elif ($matches | length) > 1 or $matches[0].is_page then
            error("ambiguous or page-backed definition: \($want[$key])")
          else
            $matches[0] as $current
            | $want | with_entries(select(.value != $current[.key]))
            | select(length > 0) | {id: $current.id, body: .}
          end
      ')
      while IFS= read -r change; do
        [[ -n $change ]] || continue
        id=$(jq -r '.id // empty' <<<"$change")
        payload=$(jq -c '.body' <<<"$change")
        if [[ -n $id ]]; then
          request PATCH "$path/$(uri "$id")" "$payload" >/dev/null
        else
          request POST "$path" "$payload" >/dev/null
        fi
      done <<<"$changes"
    }

    bank_ids=$(jq -r 'keys[]' "$banks_json")
    while IFS= read -r bank_id; do
      [[ -n $bank_id ]] || continue
      bank=$(jq -c --arg id "$bank_id" '.[$id]' "$banks_json")
      body=$(jq -c '{updates: .config}' <<<"$bank")
      bank_path="/v1/default/banks/$(uri "$bank_id")"
      request PATCH "$bank_path/config" "$body" >/dev/null
      echo "bank $bank_id: config applied"

      directives=$(jq -c '.directives // []' <<<"$bank")
      if [[ $directives != '[]' ]]; then
        existing=$(list_items "$bank_path/directives?active_only=false" '{id, name, content, priority, is_active}')
        reconcile "$bank_path/directives" name "$directives" '{}' <<<"$existing"
      fi

      # Page defaults only apply at creation. PATCH merges the supplied fields
      # into the stored trigger, leaving mode, scope and full_refresh_cron alone.
      policy=$(jq -c '
        .updates | (.page_default_trigger // .knowledge_page_default_trigger // {})
        | with_entries(select(.key == "refresh_after_consolidation" or .key == "refresh_cron"))
        | if length > 0 then {trigger: .} else {} end
      ' <<<"$body")
      desired_models=$(jq -c '.mentalModels // []' <<<"$bank")
      [[ $policy != '{}' || $desired_models != '[]' ]] || continue
      models=$(list_items "$bank_path/mental-models?detail=content" '{id, name, source_query, max_tokens, is_page, trigger}')
      if [[ $desired_models != '[]' ]]; then
        # Plain models, unlike pages, need the trigger in the create request.
        reconcile "$bank_path/mental-models" id "$desired_models" "$policy" <<<"$models"
      fi
      [[ $policy != '{}' ]] || continue
      outdated=$(jq -r --argjson policy "$policy" '
        .trigger as $current
        | select(any($policy.trigger | to_entries[]; $current[.key] != .value))
        | .id
      ' <<<"$models")
      while IFS= read -r model_id; do
        [[ -n $model_id ]] || continue
        request PATCH "$bank_path/mental-models/$(uri "$model_id")" "$policy" >/dev/null
        echo "bank $bank_id: mental model $model_id refresh schedule applied"
      done <<<"$outdated"
    done <<<"$bank_ids"
  '';
}
