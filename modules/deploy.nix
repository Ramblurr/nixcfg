{ config, lib, ... }:
{
  options.nixcfg.deploy = {
    approval = lib.mkOption {
      type = lib.types.enum [
        "agent"
        "casey"
      ];
      default = "agent";
      description = "Who may approve deployment to this machine, including its guests.";
    };
    sshAlias = lib.mkOption {
      type = lib.types.str;
      default = config.networking.hostName;
      defaultText = lib.literalExpression "config.networking.hostName";
      description = "SSH alias for the machine that runs the activation.";
    };
    program = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "Activation program relative to the system toplevel, or null to use switch-to-configuration.";
    };
  };
}
