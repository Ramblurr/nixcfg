{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
{
  imports = [ inputs.pinpam.nixosModules.default ];

  security.pinpam = {
    enable = true;
    polkit.enableAgentTpmAccess = true;
    # Upstream's custom phase list omits checks and ELF fixups.
    package = inputs.pinpam.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
      phases = [
        "unpackPhase"
        "patchPhase"
        "configurePhase"
        "buildPhase"
        "checkPhase"
        "installPhase"
        "fixupPhase"
      ];
      postPatch = (old.postPatch or "") + ''
        substituteInPlace "$cargoDepsCopy/tss-esapi-7.7.0/src/constants/property_tag.rs" \
          --replace-fail 'MaxCapBuffer = TPM2_PT_MAX_CAP_BUFFER,' 'MaxCapBuffer = TPM2_PT_MAX_CAP_BUFFER,
            FirmwareSvn = TPM2_PT_FIXED + 47,
            FirmwareMaxSvn = TPM2_PT_FIXED + 48,'
      '';
      nativeCheckInputs = (old.nativeCheckInputs or [ ]) ++ [ pkgs.swtpm ];
    });
    pin.policy = {
      minLength = 6;
      maxLength = 6;
      maxAttempts = 5;
    };
    auth = {
      enable = true;
      # Login, KDE unlocking, and Polkit prompts accept Viki's PIN.
      services = [
        "login"
        "kde"
        "polkit-1"
      ];
      preferOrderBeforeUnix = false;
      control = "sufficient";
    };
  };

  security.pam.services = lib.genAttrs [ "login" "kde" "polkit-1" ] (
    service:
    let
      passwordOrder = config.security.pam.services.${service}.rules.auth.unix.order;
    in
    {
      rules.auth = {
        pinpam.args = [ "use_first_pass" ];
        pinpam.order = lib.mkForce (passwordOrder + 2);
        pinpam-viki-only = {
          order = passwordOrder + 1;
          control = "[success=1 default=ignore]";
          modulePath = "${pkgs.linux-pam}/lib/security/pam_succeed_if.so";
          args = [
            "user"
            "!="
            "viki"
            "quiet"
          ];
        };
      };
    }
  );
}
