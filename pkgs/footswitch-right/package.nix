{
  writeShellApplication,
  jq,
  niri,
  wtype,
}:
writeShellApplication {
  name = "footswitch-right";
  runtimeInputs = [
    jq
    niri
    wtype
  ];
  text = ''
    # Right foot pedal action.
    # In Emacs, run whatever the local leader "e e" binding is in the current
    # buffer (cider-eval-last-sexp, dust-eval-last-form, ...), looked up in
    # normal state so it works from insert state too. Elsewhere, send Ctrl+C.
    # emacsclient comes from the user's PATH so it matches the running Emacs.

    app_id=$(niri msg -j focused-window | jq -r '.app_id // empty')

    if [[ $app_id == emacs ]]; then
      exec emacsclient --no-wait --eval '
        (with-selected-window (frame-selected-window (selected-frame))
          (let ((cmd (evil-with-state (quote normal)
                       (key-binding (kbd (concat doom-localleader-key " e e"))))))
            (if (commandp cmd)
                (call-interactively cmd)
              (message "footswitch: no local leader e e binding in %s" major-mode))))'
    fi

    exec wtype -M ctrl -k c -m ctrl
  '';
}
