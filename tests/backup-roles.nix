{
  configurations,
  lib,
  pkgs,
  hosts ? [
    "dewey"
    "mootforge"
  ],
}:
let
  providerSocket = "/run/onepassword-credential-provider.sock";
  providerUnit = "onepassword-credential-provider.socket";
  words =
    line: builtins.filter (w: builtins.isString w && w != "") (builtins.split "[[:space:]]+" line);
  hbaRules =
    text:
    map words (
      builtins.filter (line: builtins.match "[[:space:]]*(#.*)?" line == null) (lib.splitString "\n" text)
    );
  isLocal = rule: builtins.head rule == "local";
  ruleDatabase = rule: builtins.elemAt rule 1;
  ruleUser = rule: builtins.elemAt rule 2;
  ruleMethod = rule: builtins.elemAt rule (if isLocal rule then 3 else 4);

  instances =
    host:
    let
      cfg = configurations.${host}.config;
      containerConfigs = lib.mapAttrsToList (_: container: container.config) cfg.containers;
    in
    builtins.filter (instance: instance.services.postgresql.enable) ([ cfg ] ++ containerConfigs);
  backupRoles = rules: lib.unique (builtins.filter (lib.hasPrefix "databasus_") (map ruleUser rules));

  confinedToItsDatabases =
    rules: role:
    let
      roleRules = builtins.filter (rule: ruleUser rule == role) rules;
      applies =
        probe: rule:
        isLocal rule == isLocal probe
        && builtins.elem (ruleDatabase rule) [
          "all"
          "databasus_unrelated_database"
        ]
        && builtins.elem (ruleUser rule) [
          "all"
          role
        ];
      firstMatch = probe: lib.findFirst (applies probe) null rules;
    in
    roleRules != [ ]
    && lib.all (
      probe:
      let
        match = firstMatch probe;
      in
      match != null && ruleMethod match == "reject"
    ) roleRules;

  hbaFailures = lib.concatMap (
    host:
    lib.concatMap (
      instance:
      let
        rules = hbaRules instance.services.postgresql.authentication;
      in
      map (role: "${host}: ${role}") (
        builtins.filter (role: !(confinedToItsDatabases rules role)) (backupRoles rules)
      )
    ) (instances host)
  ) hosts;

  walFailures = lib.concatMap (
    host:
    map (_: host) (
      builtins.filter (
        instance:
        let
          rules = hbaRules instance.services.postgresql.authentication;
          replicates = builtins.any (
            rule: ruleDatabase rule == "replication" && lib.hasPrefix "databasus_" (ruleUser rule)
          ) rules;
          settings = instance.services.postgresql.settings;
        in
        replicates
        && !(
          builtins.elem (settings.summarize_wal or null) [
            "on"
            true
          ]
          && builtins.elem (settings.wal_level or null) [
            "replica"
            "logical"
          ]
        )
      ) (instances host)
    )
  ) hosts;

  loadsFromProvider =
    unit: key:
    builtins.elem "${key}:${providerSocket}" (unit.serviceConfig.LoadCredential or [ ])
    && builtins.elem providerUnit unit.requires
    && builtins.elem providerUnit unit.after;
  scriptCredentials =
    script:
    map builtins.head (
      builtins.filter builtins.isList (builtins.split "\\$CREDENTIALS_DIRECTORY/([A-Za-z0-9_]+)" script)
    );
  roleUnits =
    host:
    lib.filterAttrs (
      name: _: builtins.match "databasus-.*-role" name != null
    ) configurations.${host}.config.systemd.services;
  credentialFailures = lib.concatMap (
    host:
    lib.concatLists (
      lib.mapAttrsToList (
        name: unit:
        let
          keys = scriptCredentials unit.script;
        in
        if keys == [ ] then
          [ "${host}: ${name} reads no credential" ]
        else
          map (key: "${host}: ${name} ${key}") (builtins.filter (key: !(loadsFromProvider unit key)) keys)
      ) (roleUnits host)
    )
  ) hosts;

  davisFailures =
    let
      cfg = configurations.dewey.config;
      fileLoaded =
        path:
        let
          parts = builtins.match "/run/credentials/(.+)\\.service/([A-Za-z0-9_]+)" path;
        in
        parts != null
        && cfg.systemd.services ? ${builtins.head parts}
        && loadsFromProvider cfg.systemd.services.${builtins.head parts} (builtins.elemAt parts 1);
    in
    builtins.filter (path: !(fileLoaded path)) [
      cfg.services.davis.appSecretFile
      cfg.services.davis.adminPasswordFile
    ];
in
assert lib.assertMsg (lib.all (
  host: roleUnits host != { }
) hosts) "Every listed host must provision at least one Databasus role";
assert lib.assertMsg (
  hbaFailures == [ ]
) "Backup roles must be rejected from every database they do not back up: ${toString hbaFailures}";
assert lib.assertMsg (walFailures == [ ])
  "PostgreSQL instances with a replicating backup role need summarize_wal and wal_level replica: ${toString walFailures}";
assert lib.assertMsg (credentialFailures == [ ])
  "Backup role setup units must load the credentials they read from the 1Password provider: ${toString credentialFailures}";
assert lib.assertMsg (davisFailures == [ ])
  "Davis secret files must come from a unit that loads them from the 1Password provider: ${toString davisFailures}";
pkgs.runCommand "backup-roles" { } "touch $out"
