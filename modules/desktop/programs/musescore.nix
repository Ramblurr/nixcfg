{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.modules.desktop.programs.musescore;
  llms = config.modules.dev.llms;
  inherit (config.modules.users.primaryUser) homeDirectory;
  share = "${pkgs.mcp-musescore}/share/mcp-musescore";
  skills = [
    "mcp-musescore"
    "musescore-drum-chart"
  ];
  skillPaths = lib.genAttrs skills (name: "${share}/skills/${name}");
  mcpServer = {
    command = lib.getExe pkgs.mcp-musescore;
    args = [ ];
    env = {
      MUSESCORE_EXECUTABLE = lib.getExe pkgs.musescore;
    }
    // lib.optionalAttrs (cfg.mcp.exportDirs != [ ]) {
      MUSESCORE_EXPORT_DIRS = lib.concatStringsSep ":" cfg.mcp.exportDirs;
    };
  };
  extensionConfigFilter = pkgs.writeText "musescore-mcp-extensions.jq" ''
    def main_at($uri; $point):
      if any(.[]; .uri == $uri) then
        map(if .uri == $uri then
          .actions = ((.actions // []) as $actions
            | if any($actions[]; .code == "main")
              then $actions | map(if .code == "main" then .exec_point = $point else . end)
              else $actions + [{code: "main", exec_point: $point}]
              end)
        else . end)
      else
        . + [{uri: $uri, actions: [{code: "main", exec_point: $point}]}]
      end;

    map(if .uri == "musescore://extensions/v1/musescore-mcp-websocket.qml" then
      .actions = [(.actions // [])[] | select(.code != "main")]
    else . end)
    | main_at("musescore://extensions/v1/musescore-mcp-multi.qml"; "manually")
    | main_at("action://extensions/mcp-autostart"; "onpost_project_opened")
  '';
  antigravityPlugin = pkgs.runCommand "mcp-musescore-antigravity-plugin" { } ''
    mkdir -p $out/.antigravity-plugin $out/skills
    cp ${
      (pkgs.formats.json { }).generate "plugin.json" {
        "$schema" = "https://antigravity.google/schemas/v1/plugin.json";
        name = "mcp-musescore";
        inherit (pkgs.mcp-musescore) version;
        description = "MuseScore: edit open scores and write drum charts through the musescore MCP server.";
        license = "MIT";
      }
    } $out/.antigravity-plugin/plugin.json
    ${lib.concatMapStrings (path: "cp -r ${path} $out/skills/\n") (lib.attrValues skillPaths)}
  '';
in
{
  options.modules.desktop.programs.musescore = {
    enable = lib.mkEnableOption "MuseScore Studio and Muse Sounds Manager";
    mcp.enable = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = ''
        Install the mcp-musescore server and copy its MuseScore plugin and autostart
        extension into the user's MuseScore folders, enabling both in MuseScore's
        extensions config.json. With modules.dev.llms enabled, also register the server
        as the `musescore` MCP server and its two skills with Claude Code, Codex and
        Antigravity. Disabling this removes the Codex server entry; copied MuseScore
        files and merged Claude/Antigravity entries remain until removed manually.
      '';
    };
    mcp.exportDirs = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = lib.optionals (config.modules.desktop.xdg.enable or false) [
        "${homeDirectory}/docs/MuseScore4"
        "${homeDirectory}/tmp/music"
      ];
      description = ''
        Directories passed in MUSESCORE_EXPORT_DIRS for the musescore MCP server's
        export_score tool. Defaults to the XDG MuseScore4 and music directories when
        modules.desktop.xdg is enabled; empty uses upstream's defaults.
      '';
    };
  };

  config = lib.mkIf cfg.enable (
    lib.mkMerge [
      {
        myhm = hm: {
          home.packages = [
            pkgs.musescore
            pkgs.muse-sounds-manager
          ]
          ++ lib.optional cfg.mcp.enable pkgs.mcp-musescore;

          home.activation.musescoreMcpPlugin = lib.mkIf cfg.mcp.enable (
            let
              documentsDir =
                if hm.config.xdg.userDirs.documents != null then
                  hm.config.xdg.userDirs.documents
                else
                  "${hm.config.home.homeDirectory}/Documents";
              coreutils = lib.getExe' pkgs.coreutils;
            in
            hm.lib.hm.dag.entryAfter [ "writeBoundary" ] ''
              musescoreMcpCopy() {
                if ! ${lib.getExe' pkgs.diffutils "cmp"} -s "$1" "$2"; then
                  run ${coreutils "install"} -Dm644 "$1" "$2.new"
                  run ${coreutils "mv"} -f "$2.new" "$2"
                fi
              }

              pluginDir="${documentsDir}/MuseScore4/Plugins"
              extensionDir="${hm.config.xdg.dataHome}/MuseScore/MuseScore4/extensions"
              extensionConfig="$extensionDir/config.json"
              if [[ -L "$extensionConfig" ]]; then
                echo "MuseScore extensions config must not be a symlink: $extensionConfig" >&2
                exit 1
              fi
              if [[ -e "$extensionConfig" ]]; then
                current=$(${coreutils "cat"} "$extensionConfig")
              else
                current='[]'
              fi
              if ! ${lib.getExe pkgs.jq} -e 'type == "array"' <<< "$current" > /dev/null; then
                echo "MuseScore extensions config is not a JSON array: $extensionConfig" >&2
                exit 1
              fi
              merged=$(${lib.getExe pkgs.jq} --indent 4 -f ${extensionConfigFilter} <<< "$current")

              for name in musescore-mcp-multi.qml mcp-dock-panel.qml MuseScoreBridgeState.js; do
                musescoreMcpCopy "${share}/plugins/$name" "$pluginDir/$name"
              done

              for name in manifest.json main.js; do
                musescoreMcpCopy "${share}/extensions/mcp-autostart/$name" "$extensionDir/mcp-autostart/$name"
              done

              if [[ ! -e "$extensionConfig" ]] \
                || ! ${lib.getExe pkgs.jq} -e --argjson merged "$merged" '. == $merged' <<< "$current" > /dev/null; then
                mergedFile=$(${coreutils "mktemp"})
                printf '%s\n' "$merged" > "$mergedFile"
                musescoreMcpCopy "$mergedFile" "$extensionConfig"
                ${coreutils "rm"} -f "$mergedFile"
              fi
            ''
          );
        };
      }

      (lib.mkIf (cfg.mcp.enable && llms.enable) {
        modules.dev.llms = {
          claude = {
            state.mcpServers.musescore = mcpServer // {
              type = "stdio";
            };
            plugins = skillPaths;
          };
          codex.settings.mcp_servers.musescore = mcpServer // {
            env_vars = [
              "DBUS_SESSION_BUS_ADDRESS"
              "DISPLAY"
              "QT_QPA_PLATFORM"
              "WAYLAND_DISPLAY"
              "XAUTHORITY"
              "XDG_RUNTIME_DIR"
              "XDG_STATE_HOME"
            ];
          };
          antigravity = {
            mcpServers.musescore = mcpServer;
            plugins.mcp-musescore = antigravityPlugin;
          };
        };

        environment.etc = lib.mkIf llms.codex.enable (
          lib.mapAttrs' (name: path: lib.nameValuePair "codex/skills/${name}" { source = path; }) skillPaths
        );
      })

      (lib.mkIf (!cfg.mcp.enable && llms.enable && llms.codex.enable) {
        modules.dev.llms.codex.removeSettings = [
          [
            "mcp_servers"
            "musescore"
          ]
        ];
      })
    ]
  );
}
