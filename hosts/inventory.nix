# Public host facts only. Do not import host modules, site data, or secrets here.
# Hardware values describe the machine, not desired NixOS settings. Null means
# unknown; fill it from verified hardware information rather than guessing.
let
  hosts = {
    addams = {
      # Jane Addams - https://en.wikipedia.org/wiki/Jane_Addams
      purpose = "Router";
      system = "x86_64-linux";
      channel = "unstable";
      role = "server";
      board = "Lenovo ThinkCentre M720q (312D)";
      cpu = "Intel Core i5-8400T";
      ramMiB = 65536;
      gpu = "Intel UHD Graphics 630";
    };
    debord = {
      # Guy Debord - https://en.wikipedia.org/wiki/Guy_Debord
      purpose = "Home production server and Home Assistant";
      documentation = "https://notes.binaryelysium.com/HomeOps/";
      system = "x86_64-linux";
      channel = "unstable";
      role = "server";
      board = "Intel NUC12WSBi5 (NUC12WSHi5)";
      cpu = "Intel Core i5-1240P";
      ramMiB = 65536;
      gpu = "Intel Iris Xe Graphics";
    };
    dewey = {
      # John Dewey - https://en.wikipedia.org/wiki/John_Dewey
      purpose = "Home production server";
      documentation = "https://notes.binaryelysium.com/HomeOps/";
      system = "x86_64-linux";
      channel = "unstable";
      role = "server";
      board = "Intel NUC10i5FNB (NUC10i5FNH)";
      cpu = "Intel Core i5-10210U";
      ramMiB = 65536;
      gpu = "Intel UHD Graphics (Comet Lake-U)";
    };
    james = {
      # William James - https://en.wikipedia.org/wiki/William_James
      purpose = "Hetzner VPS";
      system = "x86_64-linux";
      channel = "unstable";
      role = "cloud";
      board = "KVM Q35 (Hetzner vServer)";
      cpu = "AMD EPYC-Milan (2 vCPUs)";
      ramMiB = 8000;
      gpu = "Virtio 1.0 GPU";
    };
    ludwig = {
      # Ludwig Wittgenstein - https://en.wikipedia.org/wiki/Ludwig_Wittgenstein
      purpose = "Offsite replica NAS";
      system = "x86_64-linux";
      channel = "stable";
      role = "server";
      board = "ASRock Rack C3558D4I-4L (iXsystems TrueNAS Mini 3.0 X)";
      cpu = "Intel Atom C3558";
      ramMiB = 16384;
      gpu = "ASPEED Graphics Family";
    };
    mali = {
      purpose = "Storage NAS";
      documentation = "https://notes.binaryelysium.com/HomeOps/NAS/";
      system = "x86_64-linux";
      channel = "stable";
      role = "server";
      board = "Supermicro X11SCH-F";
      cpu = "Intel Core i3-8100";
      ramMiB = 65536;
      gpu = "ASPEED Graphics Family";
    };
    mootforge = {
      purpose = "Trusted Nix builder and CI host";
      system = "x86_64-linux";
      channel = "unstable";
      role = "server";
      board = "Intel NUC10i7FNB (NUC10i7FNH)";
      cpu = "Intel Core i7-10710U";
      ramMiB = 65536;
      gpu = "Intel UHD Graphics (Comet Lake-U)";
    };
    octoprint = {
      purpose = "3D printer controller";
      system = "aarch64-linux";
      channel = "stable";
      role = "server";
      isRpi = true;
      board = "Raspberry Pi 4 Model B Rev 1.5";
      cpu = "ARM Cortex-A72 (4 cores)";
      ramMiB = 2048;
      gpu = "Broadcom BCM2711 V3D";
      siteInterface = "wlan0";
    };
    peirce = {
      # Charles Sanders Peirce - https://en.wikipedia.org/wiki/Charles_Sanders_Peirce
      purpose = "Home production server";
      system = "x86_64-linux";
      channel = "unstable";
      role = "server";
      board = "Gigabyte Z390 I AORUS PRO WIFI-CF";
      cpu = "Intel Core i5-9600K";
      ramMiB = 65536;
      gpu = "NVIDIA GeForce GTX 1070 Ti";
    };
    homeassistant = {
      purpose = "Home Assistant";
      role = "vm";
      os = "haos";
      managed = false;
      parent = "debord";
      hypervisor = "libvirt";
      showInReadme = false;
    };
    quine = {
      # Willard Van Orman Quine - https://en.wikipedia.org/wiki/Willard_Van_Orman_Quine
      purpose = "Primary workstation";
      documentation = "https://notes.binaryelysium.com/HomeOps/PrimaryWorkstation/";
      system = "x86_64-linux";
      channel = "unstable";
      role = "desktop";
      board = "ASUS ProArt X670E-CREATOR WIFI";
      cpu = "AMD Ryzen 9 7950X3D";
      ramMiB = 65536;
      gpu = "NVIDIA GeForce RTX 4090";
    };
    rpi4 = {
      purpose = "Raspberry Pi 4 SD card base configuration";
      system = "aarch64-linux";
      channel = "stable";
      role = "inactive";
      showInReadme = false;
      isRpi = true;
      board = "Raspberry Pi 4";
    };
    thingstead = {
      purpose = "Moot agent VM host";
      system = "x86_64-linux";
      channel = "unstable";
      role = "server";
      board = "Intel NUC10i7FNB (NUC10i7FNH)";
      cpu = "Intel Core i7-10710U";
      ramMiB = 65536;
      gpu = "Intel UHD Graphics (Comet Lake-U)";
    };
    thinkpad1 = {
      purpose = "Family laptop";
      system = "x86_64-linux";
      channel = "stable";
      role = "laptop";
      board = "Lenovo ThinkPad X13 Yoga Gen 1";
      cpu = "Intel Core i5-10310U";
      ramMiB = 16384;
      gpu = "Intel UHD Graphics";
      siteHostname = "laptop-lenovo-wired";
      siteInterface = "dock";
    };
    witt = {
      # Ludwig Wittgenstein - https://en.wikipedia.org/wiki/Ludwig_Wittgenstein
      purpose = "Travel laptop";
      system = "x86_64-linux";
      channel = "unstable";
      role = "laptop";
      board = "Framework 13 (AMD 7040 series)"; # hosts/witt/hardware.nix
      cpu = "AMD Ryzen 5 7640U";
      ramMiB = 32768;
      gpu = "AMD Radeon 760M";
    };
    work = {
      purpose = "Work VM";
      role = "vm";
      os = null;
      managed = false;
      parent = "quine";
      hypervisor = "libvirt";
      showInReadme = false;
    };
    wyoming-satellite-bedroom = {
      purpose = "Bedroom voice satellite";
      system = "aarch64-linux";
      channel = "stable";
      role = "server";
      showInReadme = false;
      isRpi = true;
      board = "Raspberry Pi 4"; # hosts/wyoming-satellite-bedroom/hardware.nix
      siteInterface = "wlan0";
    };
    zigbee2mqtt = {
      purpose = "Zigbee controller";
      role = "server";
      os = "debian";
      managed = false;
      showInReadme = false;
      board = "Raspberry Pi 4 Model B Rev 1.5";
      ramMiB = 2048;
      siteHostname = "zigbee2mqtt0";
      siteInterface = "eth0";
    };
  };
in
builtins.mapAttrs (
  _: host:
  {
    os = "nixos";
    managed = true;
    isRpi = false;
    board = null;
    cpu = null;
    ramMiB = null;
    gpu = null;
  }
  // host
) hosts
