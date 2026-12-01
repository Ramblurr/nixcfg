{
  imports = [
    (import ../moot-builder.nix {
      vcpu = 4;
      mem = 12288;
      zvolSize = 24576;
    })
  ];
  fleet.purpose = "Moot Nix builder for outstead";
}
