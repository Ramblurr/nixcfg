{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:
let
  cfg = config.modules.dev.llms;
  instructions = lib.concatStringsSep "\n\n" (
    lib.filter (s: s != "") (
      [
        cfg.agents.preamble
        cfg.pi.agents.preamble
        cfg.agents.extraText
        cfg.pi.agents.extraText
      ]
      ++ map builtins.readFile (cfg.agents.extraFiles ++ cfg.pi.agents.extraFiles)
    )
  );
in
{
  options.modules.dev.llms.pi = {
    package = lib.mkOption {
      type = lib.types.package;
      default = inputs.llm-agents.packages.${pkgs.stdenv.hostPlatform.system}.pi;
      description = "Pi CLI package.";
    };
    finalPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      default =
        if cfg.launchEnv == "" then
          cfg.pi.package
        else
          pkgs.writeShellScriptBin "pi" ''
            ${cfg.launchEnv}
            exec ${lib.getExe cfg.pi.package} "$@"
          '';
      description = "Pi package with the launch environment.";
    };
    extensions = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [ ];
      description = "Pi packages every instance loads after its own.";
    };
    instances = lib.mkOption {
      type = lib.types.attrsOf lib.types.attrs;
      default = { };
      description = "Host-declared Pi instances, using programs.pi.instances fields.";
    };
  };
  config = lib.mkIf (cfg.enable && cfg.pi.enable) {
    myhm = {
      imports = [ ./pi-nix.nix ];
      home.packages = lib.optional (
        cfg.onepasswordConnect.tokenFile != null
      ) cfg.onepasswordConnect.package;
      programs.pi = {
        enable = true;
        package = cfg.pi.finalPackage;
        instances = lib.mapAttrs (
          _: instance:
          instance
          // {
            instructions = lib.optionalString (cfg.agents.enable && cfg.pi.agents.enable) (
              instance.instructions or instructions
            );
            settings =
              let
                settings = lib.recursiveUpdate cfg.pi.settings (instance.settings or { });
              in
              settings
              // lib.optionalAttrs (cfg.pi.extensions != [ ]) {
                packages = settings.packages or [ ] ++ map toString cfg.pi.extensions;
              };
            models =
              if (instance.models or null) == null && cfg.pi.models == { } then
                null
              else
                lib.recursiveUpdate cfg.pi.models (
                  if (instance.models or null) == null then { } else instance.models
                );
          }
        ) cfg.pi.instances;
      };
    };
  };
}
