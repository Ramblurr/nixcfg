{
  defaults = {
    networking.dhcpcd.extraConfig = ''
      interface eth0
      noarp
    '';
  };
}
