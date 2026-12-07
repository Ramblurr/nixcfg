{
  config,
  lib,
  pkgs,
  ...
}:
let
  llmProxyHost = lib.removePrefix "https://" config.modules.dev.llms.proxy.url;
  socatForward =
    {
      description,
      from,
      to,
      extraFamilies ? [ ],
    }:
    {
      inherit description;
      wants = [ "network-online.target" ];
      after = [
        "network-online.target"
        "tailscaled.service"
      ];
      wantedBy = [ "multi-user.target" ];
      serviceConfig = {
        ExecStart = "${lib.getExe pkgs.socat} ${from} ${to}";
        DynamicUser = true;
        Restart = "always";
        RestartSec = 5;
        RestrictAddressFamilies = [
          "AF_VSOCK"
          "AF_INET"
        ]
        ++ extraFamilies;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
        NoNewPrivileges = true;
        CapabilityBoundingSet = "";
      };
    };
  localZfsStorageXml = pkgs.writeText "zfs-local.xml" ''
    <pool type='zfs'>
      <name>zfs-local</name>
      <uuid>fc626111-d7a2-4c1a-87e3-fb38f3b3f214</uuid>
      <capacity unit='bytes'>0</capacity>
      <allocation unit='bytes'>0</allocation>
      <available unit='bytes'>0</available>
      <source>
        <name>rpool/encrypted/safe/vms</name>
      </source>
      <target>
        <path>/dev/zvol/rpool/encrypted/safe/vms</path>
      </target>
    </pool>
  '';
  vpnVlanNetXml = pkgs.writeText "brvpn70.xml" ''
    <network>
      <name>brvpn70</name>
      <uuid>3e724900-e50e-43ae-ac5e-4ffd90d4ac5f</uuid>
      <forward mode='bridge'/>
      <bridge name='brvpn70'/>
    </network>
  '';

  primaryVlanNetXml = pkgs.writeText "brprim4.xml" ''
    <network>
      <name>brprim4</name>
      <uuid>6dea79f2-1512-40c6-a2a3-ed0b15a9c72d</uuid>
      <forward mode='bridge'/>
      <bridge name='brprim4'/>
    </network>
  '';
in
{

  systemd.tmpfiles.rules = [
    "d /persist/var/lib/libvirt 0775 root root -"
    "d /persist/var/lib/libvirt/storage 0775 root root -"
    "L+ /persist/var/lib/libvirt/qemu/networks/brvpn70.xml - - - - ${vpnVlanNetXml}"
    "L+ /persist/var/lib/libvirt/qemu/networks/brprim4.xml - - - - ${primaryVlanNetXml}"
    "L+ /persist/var/lib/libvirt/storage/zfs-local.xml - - - - ${localZfsStorageXml}"
  ];
  environment.persistence."/persist" = {
    # Keep libvirt VM definitions, nvram, storage/network metadata, and
    # qemu/autostart symlinks across impermanent-root reboots.
    directories = [ "/var/lib/libvirt" ];
    files = [
      {
        # libvirt 12+ stores its secret encryption key as a systemd encrypted
        # credential. Persist the systemd host credential key too; otherwise
        # the encrypted libvirt key survives reboot but cannot be decrypted.
        file = "/var/lib/systemd/credential.secret";
        parentDirectory = {
          user = "root";
          group = "root";
          mode = "0755";
        };
      }
    ];
  };
  virtualisation.libvirtd = {
    enable = true;
    allowedBridges = [
      "virbr0"
      "brprim4"
      "brvpn70"
    ];
  };
  boot.kernel.sysctl = {
    "net.ipv4.conf.all.forwarding" = true;
  };

  boot.kernelModules = [ "vfio-pci" ];

  systemd.services =
    lib.mapAttrs (_: socatForward) {
      work-vm-llm-proxy = {
        description = "Work VM (vsock CID 3) plain HTTP on vsock 8317 to the LLM proxy over TLS";
        from = "VSOCK-LISTEN:8317,reuseaddr,fork";
        to = "OPENSSL:${llmProxyHost}:443,verify=1,cafile=/etc/ssl/certs/ca-certificates.crt";
        extraFamilies = [
          "AF_INET6"
          "AF_UNIX"
        ];
      };
      work-vm-t3 = {
        description = "Quine loopback port 3783 to the work VM's T3 server over vsock";
        from = "TCP-LISTEN:3783,bind=127.0.0.1,reuseaddr,fork";
        to = "VSOCK-CONNECT:3:3773";
      };
    }
    // {
      work-vm-t3-serve = {
        description = "Tailscale Serve HTTPS 8445 for the work VM's T3 server; T3 rejects loopback addresses for remote environments";
        wants = [ "tailscaled.service" ];
        after = [
          "tailscaled.service"
          "work-vm-t3.service"
        ];
        wantedBy = [ "multi-user.target" ];
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          ExecStartPre = "${lib.getExe config.services.tailscale.package} wait --timeout=5m";
          ExecStart = "${lib.getExe config.services.tailscale.package} serve --bg --https=8445 http://127.0.0.1:3783";
          ExecStop = "${lib.getExe config.services.tailscale.package} serve --https=8445 off";
          Restart = "on-failure";
          RestartSec = "30s";
        };
      };
    };

  #services.nfs.server.enable = true;

  # Add firewall exception for VirtualBox provider
  #networking.firewall.extraCommands = ''
  #  ip46tables -I INPUT 1 -i vboxnet+ -p tcp -m tcp --dport 2049 -j ACCEPT
  #'';

  # Add firewall exception for libvirt provider when using NFSv4
  #networking.firewall.interfaces."virbr1" = {
  #  allowedTCPPorts = [ 2049 ];
  #  allowedUDPPorts = [ 2049 ];
  #};
}
