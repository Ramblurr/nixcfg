{ inputs, pkgs }:
let
  images = import ../modules/services/opencloud-images.nix;
  pull =
    image: hash:
    pkgs.dockerTools.pullImage {
      imageName = image.name;
      imageDigest = image.digest;
      finalImageTag = image.tag;
      inherit hash;
    };
  opencloudImage = pull images.opencloud "sha256-dfY7MFdkZpS8CgrDZ03KNR/NXTKh2wRMSNxbC3OURFs=";
  officeImage = pull images.office "sha256-JrLkcmIRZhfrAg2f3QUxpAs0k2EK9hgI/tcEjWpwR8Q=";
  officeStubImage = pkgs.dockerTools.buildImage {
    name = "opencloud-office-stub";
    tag = "test";
    copyToRoot = pkgs.runCommand "office-stub-root" { } ''
      mkdir -p $out/srv/hosting
      printf '%s\n' '<wopi-discovery/>' > $out/srv/hosting/discovery
    '';
    config = {
      StopSignal = "SIGKILL";
      Cmd = [
        "${pkgs.busybox}/bin/httpd"
        "-f"
        "-p"
        "80"
        "-h"
        "/srv"
      ];
    };
  };
  names = [
    "alpha"
    "beta"
  ];
  ids = {
    alpha = 3101;
    beta = 3102;
  };
  imageUnits = name: {
    "opencloud-${name}" = {
      uid = ids.${name};
      package = opencloudImage;
    };
    "opencloud-${name}-office" = {
      uid = ids.${name};
      package = if name == "alpha" then officeImage else officeStubImage;
    };
  };
  instance = quadlet: name: {
    uid = ids.${name};
    gid = ids.${name};
    subIds.start = if name == "alpha" then 100000 else 165536;
    dataMount = "/mnt/${name}";
    dataSource = "server:/exports/${name}";
    domain = "${name}.example.test";
    listenAddress = if name == "alpha" then "127.0.0.1" else "0.0.0.0";
    ports =
      if name == "alpha" then
        {
          app = 9200;
          office = 9201;
        }
      else
        {
          app = 9300;
          office = 9301;
        };
    image = quadlet.images."opencloud-${name}".ref;
    environmentFile = "/run/opencloud-test/${name}.env";
    oidc.issuer = "https://127.0.0.1:9200";
    environment = {
      OC_LOG_LEVEL = "warn";
      OC_URL = "https://127.0.0.1:9200";
      PROXY_TLS = "true";
      OC_EXCLUDE_RUN_SERVICES = "";
      OC_INSECURE = "true";
      PROXY_AUTOPROVISION_ACCOUNTS = "false";
      COLLABORATION_APP_ADDR = "http://opencloud-${name}-office";
    };
    office = {
      domain = "docs-${name}.example.test";
      image = quadlet.images."opencloud-${name}-office".ref;
      environmentFile = "/run/opencloud-test/${name}-office.env";
    };
  };
in
pkgs.testers.runNixOSTest {
  name = "opencloud-rootless-nfs";
  globalTimeout = 900;
  nodes.server = { lib, ... }: {
    services.nfs.server = {
      enable = true;
      exports = lib.concatMapStringsSep "\n" (
        name: "/exports/${name} client(rw,sync,no_subtree_check,root_squash)"
      ) names;
    };
    networking.firewall.allowedTCPPorts = [ 2049 ];
    systemd.tmpfiles.rules = map (
      name: "d /exports/${name} 0700 ${toString ids.${name}} ${toString ids.${name}} - -"
    ) names;
    environment.systemPackages = [ pkgs.attr ];
    system.stateVersion = "26.05";
  };
  nodes.client = { config, lib, ... }: {
    imports = [
      (import ../modules/quadlet-nix.nix inputs)
      ../modules/services/opencloud.nix
      ../modules/mount-retry.nix
    ];
    modules.services.opencloud.instances = lib.genAttrs names (instance config.virtualisation.quadlet);
    modules.mount-retry = {
      mountPoints = map (name: "/mnt/${name}") names;
      timeoutSec = "5s";
      retryInterval = "2s";
    };
    virtualisation = {
      memorySize = 12288;
      cores = 4;
      diskSize = 32768;
      quadlet.images = lib.mkMerge (map imageUnits names);
      # Bind test tools, not replacement applications, into the real containers.
      quadlet.containers = lib.genAttrs (map (name: "opencloud-${name}") names) (_: {
        containerConfig.Volume = [ "/nix/store:/nix/store:ro" ];
      });
      fileSystems = lib.genAttrs (map (name: "/mnt/${name}") names) (path: {
        device = "server:/exports/${builtins.baseNameOf path}";
        fsType = "nfs";
        options = [
          "vers=4.2"
          "noac"
          "hard"
          "nofail"
        ];
      });
    };
    networking.firewall.enable = false;
    # Keep test-network addresses until NFS teardown has completed. The legacy
    # scripted test interface removes them before returning NFS delegations.
    networking.useNetworkd = true;
    boot.supportedFilesystems = [ "nfs" ];
    environment.systemPackages = [
      pkgs.attr
      pkgs.jq
    ];
    systemd.services.opencloud-test-credentials = {
      wantedBy = [ "multi-user.target" ];
      before = map (name: "user@${toString ids.${name}}.service") names;
      serviceConfig.Type = "oneshot";
      script = lib.concatMapStringsSep "\n" (name: ''
        install -d -m 0755 /run/opencloud-test
        printf '%s\n' 'IDM_ADMIN_PASSWORD=Test-only-Password-064!' > /run/opencloud-test/${name}.env
        printf '%s\n' 'JWT_SECRET=test-only-office-${name}-064' > /run/opencloud-test/${name}-office.env
        chown ${toString ids.${name}}:${toString ids.${name}} /run/opencloud-test/${name}*.env
        chmod 0400 /run/opencloud-test/${name}*.env
      '') names;
    };
    system.stateVersion = "26.05";
  };
  testScript = ''
    import datetime
    import json

    def podman(name, args):
        return client.succeed(f"sudo -u opencloud-{name} -- podman {args}")

    def ready(name):
        port = 9200 if name == "alpha" else 9300
        client.wait_until_succeeds(f"curl -kfsS https://127.0.0.1:{port}/status.php", timeout=300)
    def office_ready(name):
        port = 9201 if name == "alpha" else 9301
        client.wait_until_succeeds(f"curl -fsS http://127.0.0.1:{port}/hosting/discovery", timeout=300)


    # The storage host is up but not serving NFS while the client boots.
    server.start()
    server.wait_for_unit("nfs-server.service")
    server.succeed("systemctl stop nfs-server.service")
    client.start()
    client.wait_for_unit("multi-user.target")
    for name in ["alpha", "beta"]:
        client.wait_until_succeeds(f"journalctl -u mnt-{name}.mount | grep -F \"mnt-{name}.mount: Failed with result 'timeout'\"", timeout=120)
        client.wait_for_unit(f"user@{3101 if name == 'alpha' else 3102}.service")
        for subids in ["/etc/subuid", "/etc/subgid"]:
            client.succeed(f"grep -Fx opencloud-{name}:{100000 if name == 'alpha' else 165536}:65536 {subids}")
        client.succeed(f"test ! -e /mnt/{name}/users && test ! -e /mnt/{name}/metadata")
        client.fail(f"curl -kfsS --max-time 5 https://127.0.0.1:{9200 if name == 'alpha' else 9300}/status.php")
    for name in ["alpha", "beta"]:
        client.wait_until_succeeds(
            f"test $(journalctl -b -o cat -u mnt-{name}.mount --grep \"Failed with result 'timeout'\" | wc -l) -ge 2"
            f" && test $(systemctl show mount-retry@mnt-{name}.mount.service -p NRestarts --value) -ge 1",
            timeout=180,
        )

    server.succeed("systemctl start nfs-server.service")
    for name in ["alpha", "beta"]:
        client.wait_until_succeeds(f"systemctl is-active mnt-{name}.mount", timeout=300)
        mount_options = set(client.succeed(f"findmnt -n -o OPTIONS /mnt/{name}").strip().split(","))
        assert {"vers=4.2", "noac", "hard"} <= mount_options
        ready(name)
        assert podman(name, f"exec opencloud-{name} id -u").strip() == "1000"
        assert podman(name, "info --format '{{.Store.GraphRoot}}'").strip().startswith(f"/var/lib/opencloud-{name}/")
        podman(name, f"exec opencloud-{name} sh -c 'echo persistent > /data/probe'")
        # Execute xattr operations inside the application's keep-id namespace.
        podman(name, f"exec opencloud-{name} ${pkgs.attr}/bin/setfattr -n user.opencloud-test -v {name} /data/probe")
        server.succeed(f"test $(stat -c %u /exports/{name}/probe) = {3101 if name == 'alpha' else 3102}")
        server.succeed(f"getfattr --only-values -n user.opencloud-test /exports/{name}/probe | grep -Fx {name}")
        podman(name, f"exec opencloud-{name} sh -c 'echo durable > /var/lib/opencloud/probe'")
        if name == "alpha":
            office_ready(name)
            podman(name, f"exec opencloud-{name}-office sh -c 'echo office-durable > /var/www/euro-office/Data/probe'")
        client.fail(f"sudo -u opencloud-{'beta' if name == 'alpha' else 'alpha'} -- cat /mnt/{name}/probe")
        client.fail(f"sudo -u opencloud-{'beta' if name == 'alpha' else 'alpha'} -- cat /var/lib/opencloud-{name}/data/probe")
        client.fail(f"sudo -u opencloud-{'beta' if name == 'alpha' else 'alpha'} -- sh -c 'echo forbidden >> /mnt/{name}/probe'")
        client.fail(f"sudo -u opencloud-{'beta' if name == 'alpha' else 'alpha'} -- sh -c 'echo forbidden >> /var/lib/opencloud-{name}/data/probe'")
        client.fail(f"sudo -u opencloud-{'beta' if name == 'alpha' else 'alpha'} -- cat /run/opencloud-test/{name}.env")
        container_id = podman(name, f"inspect --format '{{{{.Id}}}}' opencloud-{name}").strip()
        client.succeed(f"systemctl --user --machine=opencloud-{name}@ restart opencloud-{name}.service")
        ready(name)
        assert podman(name, f"inspect --format '{{{{.Id}}}}' opencloud-{name}").strip() != container_id
        podman(name, f"exec opencloud-{name} sh -c 'grep -Fx persistent /data/probe; grep -Fx durable /var/lib/opencloud/probe'")

    # Office fails before the application starts and recovers later; the
    # application must still come up without anyone restarting it.
    beta = "systemctl --user --machine=opencloud-beta@"
    client.succeed(f"{beta} stop opencloud-beta.service opencloud-beta-office.service")
    office_restarts = int(client.succeed(f"{beta} show opencloud-beta-office.service -p NRestarts --value"))
    client.succeed("mv /run/opencloud-test/beta-office.env /run/opencloud-test/beta-office.env.held")
    client.succeed(f"{beta} start --no-block opencloud-beta.service")
    client.wait_until_succeeds(f"test $({beta} show opencloud-beta-office.service -p NRestarts --value) -gt {office_restarts}", timeout=60)
    client.succeed("mv /run/opencloud-test/beta-office.env.held /run/opencloud-test/beta-office.env")
    office_ready("beta")
    ready("beta")

    server.succeed("curl -kfsS https://client:9300/status.php")
    server.fail("curl --connect-timeout 3 -kfsS https://client:9200/status.php")
    assert json.loads(client.succeed("podman ps --format json")) == []
    client.shutdown()
    client.start()
    client.wait_for_unit("multi-user.target")
    for name in ["alpha", "beta"]:
        client.wait_for_unit(f"mnt-{name}.mount")
        ready(name)
        podman(name, f"exec opencloud-{name} sh -c 'grep -Fx persistent /data/probe; grep -Fx durable /var/lib/opencloud/probe'")
        client.succeed(f"sudo -u opencloud-{name} -- getfattr --only-values -n user.opencloud-test /mnt/{name}/probe | grep -Fx {name}")
        if name == "alpha":
            office_ready(name)
            podman(name, f"exec opencloud-{name}-office grep -Fx office-durable /var/www/euro-office/Data/probe")

    # The storage host disappears under established mounts and running applications.
    server.crash()
    client.execute("systemctl --no-block poweroff", check_return=False, check_output=False)
    event = client.wait_for_qmp_event(lambda event: event["event"] == "SHUTDOWN", timeout=datetime.timedelta(seconds=300))
    assert event["data"]["reason"] == "guest-shutdown", event
    client.wait_for_shutdown(timeout=datetime.timedelta(seconds=60))
  '';
}
