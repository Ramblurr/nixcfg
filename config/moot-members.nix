let
  slots = {
    homestead = {
      casey = 0;
      viki = 1;
    };
  };
  member = id: slot: {
    inherit id;
    name = "wright-${id}";
    bank = "mycroft-${id}";
    uid = 2101 + slot;
    proxyPort = 1057 + slot;
    t3Port = 3781 + slot;
  };
  checked =
    stead: bySlot:
    let
      values = builtins.attrValues bySlot;
      distinct = builtins.attrNames (
        builtins.listToAttrs (
          map (slot: {
            name = toString slot;
            value = null;
          }) values
        )
      );
    in
    if builtins.any (slot: !(builtins.isInt slot) || slot < 0) values then
      throw "config/moot-members.nix: ${stead} has a slot that is not a non-negative integer."
    else if builtins.length distinct != builtins.length values then
      throw "config/moot-members.nix: ${stead} gives two members one slot. A removed member's slot is retired; give a new member a new slot."
    else
      builtins.attrValues (builtins.mapAttrs member bySlot);
in
builtins.mapAttrs checked slots
