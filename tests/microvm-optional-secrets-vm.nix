{ inputs, pkgs }:
let
  inherit (pkgs) lib;
  sshKeys = import "${pkgs.path}/nixos/tests/ssh-keys.nix" pkgs;
  name = "zvol-guest";
  hostFile = "/persist/etc/swamp-connect-token";
  fakeValues = "/run/fake-op";
  required = "/run/host-secrets";
  optional = "/run/optional-host-secrets";
  reference = item: "op://test/${item}/password";

  op = pkgs.writeShellScriptBin "op" ''
    item=$(echo "$3" | cut -d/ -f4)
    exec cat ${fakeValues}/"$item"
  '';

  record =
    service:
    pkgs.writeShellScript "record-${service}" ''
      cd "$CREDENTIALS_DIRECTORY"
      for id in *; do printf '%s=%s\n' "$id" "$(cat "$id")"; done > /run/${service}-seen
      exec sleep infinity
    '';
  consumer = service: loads: {
    wantedBy = [ "multi-user.target" ];
    unitConfig = {
      RequiresMountsFor = lib.unique (map (entry: dirOf (lib.last (lib.splitString ":" entry))) loads);
      StartLimitIntervalSec = 0;
    };
    serviceConfig = {
      LoadCredential = loads;
      ExecStart = record service;
      Restart = "always";
      RestartSec = 3;
    };
  };

  guest = inputs.self.lib.nixcfg.mkGuest name {
    hostPath = ./fixtures/zvol-guest;
    extraModules = [
      {
        modules.microvm-guest = {
          hostSecrets.enable = true;
          optionalHostSecrets.enable = true;
        };
        systemd.services = {
          core = consumer "core" [ "core:${required}/core" ];
          sibling = consumer "sibling" [ "op:${optional}/sibling-op" ];
          swamp = consumer "swamp" [
            "file:${optional}/swamp-file"
            "op:${optional}/swamp-op"
          ];
        };
      }
    ];
  };

  hostModule = {
    imports = [
      inputs.microvm.nixosModules.host
      inputs.impermanence.nixosModules.impermanence
      ../modules/motd.nix
      ../modules/microvm-host
      ../modules/services/onepassword-systemd-credentials.nix
    ];
    modules.services.onepassword-systemd-credentials = {
      enable = true;
      package = op;
      connectHosts = [ "https://127.0.0.1:1" ];
      bootstrapTokenFile = "/run/test-bootstrap-token";
      lookupRetrySeconds = 2;
      lookupTimeoutSeconds = 1;
      microvmSecrets.${name}.core = reference "core";
      microvmOptionalSecrets.${name} = {
        swamp-file = hostFile;
        swamp-op = reference "swamp";
        sibling-op = reference "sibling";
      };
    };
  };

  failedAssertions =
    extra:
    map (a: a.message) (
      lib.filter (a: !a.assertion)
        (inputs.nixpkgs.lib.nixosSystem {
          specialArgs = { inherit inputs; };
          modules = [
            hostModule
            extra
            {
              nixpkgs.pkgs = pkgs;
              networking.hostName = "debord";
              modules.microvm-host.baseZfsDataset = "tank/microvms";
              system.stateVersion = "26.05";
            }
          ];
        }).config.assertions
    );
  refuses =
    message: extra:
    lib.assertMsg (lib.elem message (failedAssertions extra)) "expected the host to refuse: ${message}";
in
assert refuses "A MicroVM's optional secret must not share a name with its required one." {
  modules.services.onepassword-systemd-credentials.microvmOptionalSecrets.${name}.core =
    reference "core";
};
assert refuses "A MicroVM secret file must not come from the Nix store." {
  modules.services.onepassword-systemd-credentials.microvmOptionalSecrets.${name}.store =
    "${pkgs.hello}/bin/hello";
};
pkgs.testers.runNixOSTest {
  name = "microvm-optional-secrets";
  node.specialArgs = { inherit inputs; };

  nodes.host = {
    imports = [ hostModule ];
    environment.persistence."/persist".directories = [ "/var/lib/nixos" ];
    modules.microvm-host = {
      enable = true;
      baseZfsDataset = "tank/microvms";
    };
    microvm.vms.${name} = {
      evaluatedConfig = guest;
      autostart = false;
    };
    boot.supportedFilesystems = [ "zfs" ];
    networking.hostId = "8425e349";
    networking.useNetworkd = true;
    systemd.tmpfiles.rules = [ "f /run/test-bootstrap-token 0600 root root - bootstrap" ];
    virtualisation = {
      cores = 4;
      memorySize = 3072;
      emptyDiskImages = [ 4096 ];
      qemu.options = [
        "-cpu"
        "host"
      ];
    };
    environment.etc."microvm-test-key" = {
      source = sshKeys.snakeOilEd25519PrivateKey;
      mode = "0600";
    };
    programs.ssh.extraConfig = ''
      Host vsock-mux/*
        User root
        IdentityFile /etc/microvm-test-key
        BatchMode yes
        StrictHostKeyChecking no
        UserKnownHostsFile /dev/null
    '';
  };

  testScript = ''
    import json
    import shlex

    state = "/var/lib/microvms/${name}"
    ssh = f"ssh -n root@vsock-mux/{state}/notify.vsock"
    host_optional = "/run/microvms/optional-secrets/${name}"
    values = []


    def guest(cmd):
        return host.succeed(f"{ssh} {shlex.quote(cmd)}")


    def guest_fails(cmd):
        host.fail(f"{ssh} {shlex.quote(cmd)}")


    def materializer(file):
        return f"microvm-secret-${name}-{file}.service"


    def put(source, value):
        values.append(value)
        if source == "file":
            host.succeed(f"printf %s {value} > ${hostFile}")
        else:
            host.succeed(f"printf %s {value} > ${fakeValues}/{source} && chmod 0644 ${fakeValues}/{source}")


    def seen(service):
        return dict(line.split("=", 1) for line in guest(f"cat /run/{service}-seen").splitlines())


    def wait_seen(service, expected):
        host.wait_until_succeeds(
            f"{ssh} " + shlex.quote(f"systemctl is-active {service} && cat /run/{service}-seen"), timeout=60
        )
        assert seen(service) == expected, (service, seen(service))


    def guest_files():
        return sorted(guest("ls -A ${optional}").split())


    def identity():
        return {
            "boot": guest("cat /proc/sys/kernel/random/boot_id").strip(),
            "vm": host.succeed("systemctl show -P InvocationID microvm@${name}.service").strip(),
            "host root": host.succeed(f"stat -c %i {host_optional}").strip(),
            "guest root": guest("stat -c %i ${optional}").strip(),
            "core": guest("systemctl show -P MainPID core").strip(),
        }


    def boot_guest():
        host.succeed("systemctl start microvm@${name}.service")
        host.wait_until_succeeds(f"{ssh} true", timeout=300)
        guest("systemctl is-system-running --wait || true")


    host.start()
    host.wait_for_unit("multi-user.target")
    host.succeed(
        "zpool create -O mountpoint=none tank /dev/vdb",
        "install -d -m 0755 ${fakeValues}",
        "install -d -m 0700 /persist/etc",
    )
    for source, value in [("core", "core-v1"), ("sibling", "sibling-v1"), ("swamp", "swamp-v1"), ("file", "file-v1")]:
        put(source, value)

    with subtest("every source present: each file reaches the guest, root-only"):
        boot_guest()
        wait_seen("core", {"core": "core-v1"})
        wait_seen("sibling", {"op": "sibling-v1"})
        wait_seen("swamp", {"file": "file-v1", "op": "swamp-v1"})
        assert guest_files() == ["sibling-op", "swamp-file", "swamp-op"], guest_files()
        assert guest("stat -c '%U:%G %a' ${optional} ${optional}/swamp-file").split("\n")[:2] == ["root:root 700", "root:root 400"]

    with subtest("rotation: restarting a file's unit updates the running guest, and restarting the consumer loads it"):
        before = identity()
        put("file", "file-v2")
        put("swamp", "swamp-v2")
        assert seen("swamp") == {"file": "file-v1", "op": "swamp-v1"}
        host.succeed(f"systemctl restart {materializer('swamp-file')} {materializer('swamp-op')}")
        assert guest("cat ${optional}/swamp-file") == "file-v2"
        assert guest("cat ${optional}/swamp-op") == "swamp-v2"
        guest("systemctl restart swamp")
        wait_seen("swamp", {"file": "file-v2", "op": "swamp-v2"})
        assert identity() == before, (before, identity())

    for case, prepare in [("a missing", "rm ${hostFile}"), ("an empty", ": > ${hostFile}")]:
        with subtest(f"{case} host file removes the guest's copy and fails only its consumer"):
            before = identity()
            host.succeed(prepare)
            host.fail(f"systemctl restart {materializer('swamp-file')}")
            host.fail(f"ls -A {host_optional} | grep -q swamp-file")
            assert guest_files() == ["sibling-op", "swamp-op"], guest_files()
            guest_fails("systemctl restart swamp")
            guest("systemctl is-active core sibling")
            assert identity() == before, (before, identity())
            put("file", "file-v3")
            host.succeed(f"systemctl start {materializer('swamp-file')}")

    with subtest("a failed lookup removes the guest's copy, and recovery needs no guest restart"):
        before = identity()
        host.succeed("rm ${fakeValues}/swamp")
        host.fail(f"systemctl restart {materializer('swamp-op')}")
        assert guest_files() == ["sibling-op", "swamp-file"], guest_files()
        guest_fails("systemctl restart swamp")
        put("swamp", "swamp-v3")
        host.succeed(f"systemctl start {materializer('swamp-op')}")
        # The consumer's Restart= picks the file up on its own.
        wait_seen("swamp", {"file": "file-v3", "op": "swamp-v3"})
        assert identity() == before, (before, identity())

    with subtest("a guest restart with Swamp's sources absent: the guest and its core run, the consumer fails closed"):
        host.succeed("rm ${hostFile} ${fakeValues}/swamp")
        host.succeed("systemctl restart microvm@${name}.service")
        host.wait_until_succeeds(f"{ssh} true", timeout=300)
        guest("systemctl is-system-running --wait || true")
        host.succeed(f"systemctl is-active microvm@${name}.service microvm-secrets-${name}.service {materializer('sibling-op')}")
        host.fail(f"systemctl is-active {materializer('swamp-file')}")
        host.fail(f"systemctl is-active {materializer('swamp-op')}")
        wait_seen("core", {"core": "core-v1"})
        wait_seen("sibling", {"op": "sibling-v1"})
        assert guest_files() == ["sibling-op"], guest_files()
        guest_fails("systemctl is-active swamp")
        guest("test ! -e /run/swamp-seen")

    with subtest("only the intended service gets each file"):
        for service, ids in [("core", ["core"]), ("sibling", ["op"])]:
            assert guest(f"ls /run/credentials/{service}.service").split() == ids, service
        for path in ["${required}/core", "${optional}/sibling-op"]:
            guest_fails(f"runuser -u nobody -- cat {path}")
        provider = host.succeed("systemctl cat onepassword-credential-provider@.service")
        credential_map = next(line.split(":", 1)[1] for line in provider.splitlines() if line.startswith("LoadCredential=credential-map:"))
        authorized = {unit: ids for unit, ids in json.loads(host.succeed(f"cat {credential_map}")).items() if "${name}" in unit}
        assert authorized == {
            "microvm-secrets-${name}.service": {"core": "${reference "core"}"},
            materializer("swamp-op"): {"swamp-op": "${reference "swamp"}"},
            materializer("sibling-op"): {"sibling-op": "${reference "sibling"}"},
        }, authorized

    with subtest("no value reaches either journal"):
        journals = host.succeed("journalctl --no-pager -b") + guest("journalctl --no-pager -b")
        leaked = [value for value in values if value in journals]
        assert leaked == [], leaked
  '';
}
