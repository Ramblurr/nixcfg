{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  share = "${pkgs.mcp-musescore}/share/mcp-musescore";
  evaluateSystem =
    {
      llms,
      mcp ? true,
      xdg ? false,
    }:
    lib.evalModules {
      specialArgs = { inherit inputs pkgs; };
      modules = [
        ../modules/desktop/programs/musescore.nix
        ../modules/dev/llms/agents.nix
        ../modules/dev/llms/clients.nix
        ../modules/dev/llms/hindsight.nix
        ../modules/dev/llms/pi.nix
        ../modules/dev/llms/plugins-sync.nix
        ../modules/dev/llms/profile.nix
        ../modules/dev/llms/t3.nix
        (
          { lib, ... }:
          {
            options = {
              myhm = lib.mkOption { type = lib.types.deferredModule; };
              modules.dev.llms.enable = lib.mkEnableOption "agents";
              modules.dev.llms.onepasswordConnect = {
                tokenFile = lib.mkOption { default = null; };
                package = lib.mkOption { default = pkgs.hello; };
              };
              repo.secrets.global.domain.tailnet = lib.mkOption { default = "example.test"; };
              repo.secrets.global.domain.home = lib.mkOption { default = "home.test"; };
              assertions = lib.mkOption {
                type = lib.types.listOf lib.types.attrs;
                default = [ ];
              };
              environment = lib.mkOption {
                type = lib.types.anything;
                default = { };
              };
              services = lib.mkOption { type = lib.types.anything; };
              systemd = lib.mkOption { type = lib.types.anything; };
              users = lib.mkOption { type = lib.types.anything; };
              modules.users.primaryUser.homeDirectory = lib.mkOption { default = "/home/test"; };
              modules.users.primaryUser.username = lib.mkOption { default = "test"; };
              modules.users.primaryUser.uid = lib.mkOption { default = 1000; };
              modules.desktop.xdg.enable = lib.mkOption { default = false; };
            };
            config.modules = {
              dev.llms = {
                enable = llms;
                pi.package = pkgs.hello;
              };
              desktop = {
                xdg.enable = xdg;
                programs.musescore = {
                  enable = true;
                  mcp.enable = mcp;
                };
              };
            };
          }
        )
      ];
    };
  homeOf =
    system: extra:
    (inputs.home-manager.lib.homeManagerConfiguration {
      inherit pkgs;
      modules = [
        system.config.myhm
        extra
        {
          home.username = "test";
          home.homeDirectory = "/home/test";
          home.stateVersion = "26.05";
        }
      ];
    }).config;

  withLlms = evaluateSystem { llms = true; };
  withXdg = evaluateSystem {
    llms = true;
    xdg = true;
  };
  withoutLlms = evaluateSystem { llms = false; };
  withoutMcp = evaluateSystem {
    llms = true;
    mcp = false;
  };
  llmsOf = system: system.config.modules.dev.llms;

  home = homeOf withLlms { xdg.userDirs.documents = "$HOME/docs"; };
  defaultDocumentsHome = homeOf withLlms { };
  withoutMcpHome = homeOf withoutMcp { };
  activation = pkgs.writeShellScript "musescore-mcp-plugin-test" ''
    set -eu
    run() { "$@"; }
    ${lib.replaceStrings [ "/home/test/" ] [ "\${HOME}/" ] home.home.activation.musescoreMcpPlugin.data}
  '';

  codexEnvVars = [
    "DBUS_SESSION_BUS_ADDRESS"
    "DISPLAY"
    "QT_QPA_PLATFORM"
    "WAYLAND_DISPLAY"
    "XAUTHORITY"
    "XDG_RUNTIME_DIR"
    "XDG_STATE_HOME"
  ];
  server = {
    command = lib.getExe pkgs.mcp-musescore;
    args = [ ];
    env.MUSESCORE_EXECUTABLE = lib.getExe pkgs.musescore;
  };
in
assert (llmsOf withLlms).claude.state.mcpServers.musescore == server // { type = "stdio"; };
assert
  (llmsOf withLlms).codex.settings.mcp_servers.musescore == server // { env_vars = codexEnvVars; };
assert (llmsOf withLlms).antigravity.mcpServers.musescore == server;
assert
  (llmsOf withXdg).claude.state.mcpServers.musescore.env.MUSESCORE_EXPORT_DIRS
  == "/home/test/docs/MuseScore4:/home/test/tmp/music";
assert
  (llmsOf withXdg).codex.settings.mcp_servers.musescore.env.MUSESCORE_EXPORT_DIRS
  == "/home/test/docs/MuseScore4:/home/test/tmp/music";
assert builtins.elem [
  "mcp_servers"
  "musescore"
] (llmsOf withoutMcp).codex.removeSettings;
assert
  (llmsOf withLlms).claude.plugins == {
    mcp-musescore = "${share}/skills/mcp-musescore";
    musescore-drum-chart = "${share}/skills/musescore-drum-chart";
  };
assert
  withLlms.config.environment.etc."codex/skills/mcp-musescore".source
  == "${share}/skills/mcp-musescore";
assert
  withLlms.config.environment.etc."codex/skills/musescore-drum-chart".source
  == "${share}/skills/musescore-drum-chart";
assert home.xdg.configFile ? "claude/skills/mcp-musescore";
assert home.xdg.configFile ? "claude/skills/musescore-drum-chart";
assert lib.elem pkgs.mcp-musescore home.home.packages;
assert lib.hasInfix "/home/test/Documents/MuseScore4/Plugins"
  defaultDocumentsHome.home.activation.musescoreMcpPlugin.data;
assert lib.all (system: (llmsOf system).claude.state == { }) [
  withoutLlms
  withoutMcp
];
assert lib.all (system: !((llmsOf system).codex.settings ? mcp_servers)) [
  withoutLlms
  withoutMcp
];
assert lib.all (system: (llmsOf system).antigravity.mcpServers == { }) [
  withoutLlms
  withoutMcp
];
assert lib.all (system: (llmsOf system).antigravity.plugins == { }) [
  withoutLlms
  withoutMcp
];
assert lib.all (system: (llmsOf system).claude.plugins == { }) [
  withoutLlms
  withoutMcp
];
assert lib.all (system: !(system.config.environment.etc or { } ? "codex/skills/mcp-musescore")) [
  withoutLlms
  withoutMcp
];
assert !(withoutMcpHome.home.activation ? musescoreMcpPlugin);
assert !(lib.elem pkgs.mcp-musescore withoutMcpHome.home.packages);
assert lib.elem pkgs.musescore withoutMcpHome.home.packages;
pkgs.runCommand "musescore-mcp-test" { nativeBuildInputs = [ pkgs.jq ]; } ''
  set -euo pipefail
  export HOME="$TMPDIR/home"
  plugins="$HOME/docs/MuseScore4/Plugins"
  extensions="$HOME/.local/share/MuseScore/MuseScore4/extensions"
  mkdir -p "$plugins" "$extensions"
  printf 'rainbow\n' > "$plugins/rainbownotes.qml"
  cat > "$extensions/config.json" <<'EOF'
  [
    {"uri": "muse://extensions/v1/rainbownotes.qml", "actions": [{"code": "main", "exec_point": "manually", "shortcut": ""}]},
    {"uri": "musescore://extensions/v1/musescore-mcp-websocket.qml", "actions": [{"code": "main", "exec_point": "manually"}, {"code": "other", "exec_point": "manually"}]}
  ]
  EOF

  ${activation}

  for file in musescore-mcp-multi.qml mcp-dock-panel.qml MuseScoreBridgeState.js; do
    test -f "$plugins/$file" && test ! -L "$plugins/$file"
    cmp "$plugins/$file" ${share}/plugins/$file
  done
  for file in manifest.json main.js; do
    test -f "$extensions/mcp-autostart/$file" && test ! -L "$extensions/mcp-autostart/$file"
    cmp "$extensions/mcp-autostart/$file" ${share}/extensions/mcp-autostart/$file
  done
  grep -qx rainbow "$plugins/rainbownotes.qml"

  jq -e '
    def entry($uri): map(select(.uri == $uri)) | .[0];
    length == 4
    and entry("muse://extensions/v1/rainbownotes.qml").actions
      == [{code: "main", exec_point: "manually", shortcut: ""}]
    and entry("musescore://extensions/v1/musescore-mcp-websocket.qml").actions
      == [{code: "other", exec_point: "manually"}]
    and entry("musescore://extensions/v1/musescore-mcp-multi.qml").actions
      == [{code: "main", exec_point: "manually"}]
    and entry("action://extensions/mcp-autostart").actions
      == [{code: "main", exec_point: "onpost_project_opened"}]
  ' "$extensions/config.json"

  cp "$extensions/config.json" config.before
  inode=$(stat -c %i "$extensions/config.json" "$plugins/musescore-mcp-multi.qml")
  ${activation}
  cmp config.before "$extensions/config.json"
  test "$inode" = "$(stat -c %i "$extensions/config.json" "$plugins/musescore-mcp-multi.qml")"

  rm "$extensions/config.json"
  ${activation}
  jq -e 'map(.uri) == ["musescore://extensions/v1/musescore-mcp-multi.qml", "action://extensions/mcp-autostart"]' \
    "$extensions/config.json"

  for bad in empty non-array symlink; do
    badHome="$TMPDIR/bad-$bad"
    badExt="$badHome/.local/share/MuseScore/MuseScore4/extensions"
    mkdir -p "$badExt"
    case "$bad" in
      empty) : > "$badExt/config.json" ;;
      non-array) printf '{}\n' > "$badExt/config.json" ;;
      symlink)
        printf '[]\n' > "$TMPDIR/config-$bad.original"
        ln -s "$TMPDIR/config-$bad.original" "$badExt/config.json"
        ;;
    esac
    if HOME="$badHome" ${activation} 2>/dev/null; then
      echo "Invalid config.json ($bad) must be rejected" >&2
      exit 1
    fi
    test ! -e "$badHome/docs/MuseScore4/Plugins/musescore-mcp-multi.qml"
    test ! -e "$badExt/mcp-autostart/manifest.json"
  done
  test -L "$TMPDIR/bad-symlink/.local/share/MuseScore/MuseScore4/extensions/config.json"
  touch "$out"
''
