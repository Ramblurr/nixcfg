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
    # Pick a window and make it niri's dynamic cast target.
    # cast-pick               click a window with the mouse and cast it
    # cast-pick --menu        pick the window from a fuzzel menu instead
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

    menu=false size=false
    for arg in "$@"; do
      case $arg in
        --clear) exec niri msg action clear-dynamic-cast-target ;;
        --cycle) cycle 1; exit ;;
        --cycle-back) cycle -1; exit ;;
        --menu) menu=true ;;
        --size) size=true ;;
        *) echo "cast-pick: unknown argument: $arg" >&2; exit 2 ;;
      esac
    done

    if $menu; then
      choice=$(niri msg -j windows |
        jq -r '.[] | "\(.id)\t\(.app_id)  \(.title)"' |
        fuzzel --dmenu --prompt 'cast> ' --with-nth 2 --accept-nth 1) || exit 0
    else
      # Prints null when the pick is cancelled with Escape.
      choice=$(niri msg -j pick-window | jq -r '.id // empty')
    fi
    [[ -n $choice ]] || exit 0

    if $size; then
      float_and_resize "$choice" 1440 900
    fi

    niri msg action set-dynamic-cast-window --id "$choice"
  '';
}
