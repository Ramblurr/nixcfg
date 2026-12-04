{
  writeShellApplication,
  fuzzel,
  jq,
  niri,
}:
writeShellApplication {
  name = "cast-pick";
  runtimeInputs = [
    fuzzel
    jq
    niri
  ];
  text = ''
    # Pick a window with fuzzel and make it niri's dynamic cast target.
    # cast-pick               pick a window and cast it
    # cast-pick --size        also float it and resize it to 1440x900
    # cast-pick --clear       show nothing
    # cast-pick --cycle       float the focused window and step it through
    #                         1920x1080, 960x1080, 960x540
    # cast-pick --cycle-back  the same, in reverse

    sizes=("1920 1080" "960 1080" "960 540")

    float_and_resize() {
      local id=$1 width=$2 height=$3 floating
      floating=$(niri msg -j windows | jq -r --argjson id "$id" '.[] | select(.id == $id) | .is_floating')
      if [[ $floating != true ]]; then
        niri msg action toggle-window-floating --id "$id"
      fi
      niri msg action set-window-width --id "$id" "$width"
      niri msg action set-window-height --id "$id" "$height"
    }

    cycle() {
      local step=$1 window id current next i
      window=$(niri msg -j focused-window)
      id=$(jq -r '.id // empty' <<<"$window")
      [[ -n $id ]] || exit 0
      current=$(jq -r '.layout.window_size | "\(.[0]) \(.[1])"' <<<"$window")
      if ((step > 0)); then next=0; else next=$((''${#sizes[@]} - 1)); fi
      for i in "''${!sizes[@]}"; do
        if [[ ''${sizes[i]} == "$current" ]]; then
          next=$(((i + step + ''${#sizes[@]}) % ''${#sizes[@]}))
          break
        fi
      done
      read -r width height <<<"''${sizes[next]}"
      float_and_resize "$id" "$width" "$height"
    }

    case ''${1:-} in
      --clear) exec niri msg action clear-dynamic-cast-target ;;
      --cycle) cycle 1; exit ;;
      --cycle-back) cycle -1; exit ;;
    esac

    choice=$(niri msg -j windows |
      jq -r '.[] | "\(.id)\t\(.app_id)  \(.title)"' |
      fuzzel --dmenu --prompt 'cast> ' --with-nth 2 --accept-nth 1) || exit 0
    [[ -n $choice ]] || exit 0

    if [[ ''${1:-} == --size ]]; then
      float_and_resize "$choice" 1440 900
    fi

    niri msg action set-dynamic-cast-window --id "$choice"
  '';
}
