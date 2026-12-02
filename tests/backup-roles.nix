{
  configurations,
  lib,
  pkgs,
  backupRoles ? {
    dewey = {
      host = {
        databasus_pg_dewey = [
          "replication"
          "postgres"
        ];
        databasus_davis = [ "davis" ];
      };
      pg-matrix.databasus_pg_matrix = [
        "replication"
        "postgres"
      ];
    };
    mootforge.host.databasus_nixbot = [ "nixbot" ];
  },
}:
let
  hosts = builtins.attrNames backupRoles;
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
  listField = field: lib.splitString "," field;

  databasusAddress = builtins.head configurations.dewey.config.site.net.mgmt.hosts4.mali;
  nixosDefaultLoopback = [
    "127.0.0.1/32"
    "::1/128"
  ];
  ipv4 = import ../lib/ipv4.nix { inherit lib; };
  containsAddress =
    cidr: address:
    cidr == "all"
    || (
      builtins.match "[0-9.]+/[0-9]+" cidr != null
      && ipv4.overlaps (ipv4.fromCidr cidr) (ipv4.fromCidr "${address}/32")
    );
  matches =
    probe: rule:
    let
      databases = listField (ruleDatabase rule);
      databaseMatches =
        if probe.database == "replication" then
          builtins.elem "replication" databases
        else
          builtins.elem "all" databases
          || builtins.elem probe.database databases
          || (builtins.elem "sameuser" databases && probe.database == probe.user);
      users = listField (ruleUser rule);
    in
    isLocal rule == probe.local
    && databaseMatches
    && (builtins.elem "all" users || builtins.elem probe.user users)
    && (probe.local || containsAddress (builtins.elemAt rule 3) probe.from);
  decision =
    rules: probe:
    let
      rule = lib.findFirst (matches probe) null rules;
    in
    if rule == null then "reject" else ruleMethod rule;

  catchAll = [
    [
      "local"
      "all"
      "all"
      "scram-sha-256"
    ]
    [
      "host"
      "all"
      "all"
      "0.0.0.0/0"
      "scram-sha-256"
    ]
  ];

  instances =
    host:
    let
      cfg = configurations.${host}.config;
    in
    { host = cfg; } // lib.mapAttrs (_: container: container.config) cfg.containers;

  hbaFailures = lib.concatLists (
    lib.mapAttrsToList (
      host: hostRoles:
      lib.concatLists (
        lib.mapAttrsToList (
          instanceName: roles:
          let
            postgresql = (instances host).${instanceName}.services.postgresql;
            rules = hbaRules postgresql.authentication;
            local = instanceName != "host";
            ruleDatabases = lib.concatMap (rule: listField (ruleDatabase rule)) rules;
            candidates = lib.unique (
              ruleDatabases
              ++ postgresql.ensureDatabases
              ++ [
                "replication"
                "postgres"
                "template1"
                "databasus_unrelated_database"
              ]
            );
            keywords = [
              "all"
              "sameuser"
              "samerole"
            ];
            discovered = lib.unique (builtins.filter (lib.hasPrefix "databasus_") (map ruleUser rules));
            roleFailures =
              role: allowed:
              let
                probe = database: {
                  inherit local database;
                  user = role;
                  from = databasusAddress;
                };
                userMatches =
                  rule:
                  lib.any (user: user == "all" || user == role || builtins.match "[+@].*" user != null) (
                    listField (ruleUser rule)
                  );
                sources = lib.subtractLists nixosDefaultLoopback (
                  lib.unique (
                    map (rule: builtins.elemAt rule 3) (
                      builtins.filter (rule: !isLocal rule && userMatches rule && ruleMethod rule != "reject") rules
                    )
                  )
                );
              in
              map (database: "${host}/${instanceName}: ${role} cannot reach ${database}") (
                builtins.filter (database: decision rules (probe database) != "scram-sha-256") allowed
              )
              ++ map (database: "${host}/${instanceName}: ${role} reaches ${database}") (
                builtins.filter (database: decision (rules ++ catchAll) (probe database) != "reject") (
                  lib.subtractLists (allowed ++ keywords) candidates
                )
              )
              ++
                lib.optional (!local && sources != [ "${databasusAddress}/32" ])
                  "${host}/${instanceName}: ${role} is accepted over TCP from ${toString sources}, not only ${databasusAddress}/32";
          in
          map (role: "${host}/${instanceName}: undeclared backup role ${role}") (
            lib.subtractLists (builtins.attrNames roles) discovered
          )
          ++ lib.concatLists (lib.mapAttrsToList roleFailures roles)
        ) hostRoles
      )
    ) backupRoles
  );

  walFailures = lib.concatLists (
    lib.mapAttrsToList (
      host: hostRoles:
      lib.concatLists (
        lib.mapAttrsToList (
          instanceName: roles:
          let
            settings = (instances host).${instanceName}.services.postgresql.settings;
            replicates = builtins.any (builtins.elem "replication") (builtins.attrValues roles);
          in
          lib.optional (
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
              && (settings.max_wal_senders or 10) > 0
              && (settings.max_replication_slots or 10) > 0
            )
          ) "${host}/${instanceName}"
        ) hostRoles
      )
    ) backupRoles
  );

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
assert lib.assertMsg (hbaFailures == [ ])
  "Backup roles must reach exactly the databases they back up, only from Databasus's address: ${lib.concatStringsSep "; " hbaFailures}";
assert lib.assertMsg (walFailures == [ ])
  "PostgreSQL instances with a replicating backup role need summarize_wal, wal_level replica, WAL senders and replication slots: ${toString walFailures}";
assert lib.assertMsg (credentialFailures == [ ])
  "Backup role setup units must load the credentials they read from the 1Password provider: ${toString credentialFailures}";
assert lib.assertMsg (davisFailures == [ ])
  "Davis secret files must come from a unit that loads them from the 1Password provider: ${toString davisFailures}";
pkgs.runCommand "backup-roles" { } "touch $out"
