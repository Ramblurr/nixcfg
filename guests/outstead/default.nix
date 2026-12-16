{
  imports = [
    (import ../moot-stead.nix {
      vcpu = 4;
      mem = 8192;
      zvolSize = 131072;
      builder = "cinder";
    })
  ];
  fleet.purpose = "Moot stead for running untrusted code";
  modules.microvm-guest.mootWright.devTools.enable = true;
}
