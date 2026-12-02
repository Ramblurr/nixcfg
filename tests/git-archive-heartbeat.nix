{
  configurations,
  lib,
  pkgs,
}:
let
  dewey = configurations.dewey.config;
  debord = configurations.debord.config;
  gickup = dewey.systemd.services.gickup;
  providerUnit = "onepassword-credential-provider.socket";
  providerSocket = dewey.systemd.sockets.onepassword-credential-provider.socketConfig.ListenStream;

  shellWords =
    command:
    map (word: lib.removeSuffix "'" (lib.removePrefix "'" (builtins.head word))) (
      builtins.filter builtins.isList (builtins.split "('[^']*'|[^ ]+)" command)
    );
  flags =
    words:
    lib.listToAttrs (
      lib.concatLists (
        lib.imap0 (
          index: word:
          lib.optional (lib.hasPrefix "--" word && index + 1 < builtins.length words) (
            lib.nameValuePair (lib.removePrefix "--" word) (builtins.elemAt words (index + 1))
          )
        ) words
      )
    );
  isReporter = command: builtins.match ".*/bin/gatus-heartbeat report .*" command != null;
  reports = map (command: flags (shellWords command)) (
    builtins.filter isReporter (lib.toList (gickup.serviceConfig.ExecStartPost or [ ]))
  );
  report = builtins.head reports;

  endpoint = lib.findFirst (
    candidate: candidate.name == report.name && candidate.group == report.group
  ) null dewey.site.gatus.externalEndpoints;
  gatusTokenVariable = lib.removePrefix "$" endpoint.token;
  gatusTokenCredential = builtins.head (
    lib.concatMap (
      line:
      lib.optional (lib.hasInfix "${gatusTokenVariable}=" line) (
        builtins.head (builtins.match ".*\\$CREDENTIALS_DIRECTORY/([A-Za-z0-9_-]+).*" line)
      )
    ) (lib.splitString "\n" debord.systemd.services.gatus-env-setup.script)
  );
  gatusConsumers = debord.modules.services.onepassword-systemd-credentials.consumers;
  deweyConsumers = dewey.modules.services.onepassword-systemd-credentials.consumers;
  tokenCredential = lib.removePrefix "%d/" report.token-file;
in
assert lib.assertMsg (
  gickup.serviceConfig.Type == "oneshot" && builtins.length reports == 1 && report.success == "true"
) "gickup must report success once, after its run completes";
assert lib.assertMsg (
  !(lib.any isReporter (lib.toList (gickup.serviceConfig.ExecStopPost or [ ])))
) "gickup must not report from ExecStopPost, which also runs after a failure";
assert lib.assertMsg (
  report.url == "https://${debord.modules.services.gatus.domain}"
) "gickup must report to debord's Gatus";
assert lib.assertMsg (endpoint != null && (endpoint.heartbeat.interval or null) != null)
  "dewey must publish a heartbeat external endpoint with gickup's group and name for debord's Gatus";
assert lib.assertMsg (
  builtins.elem "${tokenCredential}:${providerSocket}" (
    lib.toList (gickup.serviceConfig.LoadCredential or [ ])
  )
  && builtins.elem providerUnit gickup.requires
  && builtins.elem providerUnit gickup.after
) "gickup must load its heartbeat token from the 1Password provider";
assert lib.assertMsg (
  deweyConsumers.gickup.${tokenCredential} == gatusConsumers.gatus-env-setup.${gatusTokenCredential}
) "gickup must present the token debord's Gatus validates for the endpoint";
pkgs.runCommand "git-archive-heartbeat" { } "touch $out"
