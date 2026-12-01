{
  imports = [
    (import ../moot-builder.nix {
      vcpu = 6;
      mem = 24576;
      zvolSize = 49152;
    })
  ];
  fleet.purpose = "Moot Nix builder for workstead";
}
