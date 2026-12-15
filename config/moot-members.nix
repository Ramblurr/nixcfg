let
  slots = {
    homestead = {
      casey = 0;
      viki = 1;
    };
  };
  phones = {
    homestead = [
      "casey"
      "viki"
    ];
  };
  phoneBackends = {
    homestead = {
      casey = "mycroft";
      viki = "mycroft";
    };
  };
  member = stead: id: slot: {
    inherit id;
    name = "wright-${id}";
    bank = "mycroft-${id}";
    uid = 2101 + slot;
    proxyPort = 1057 + slot;
    t3Port = 3781 + slot;
    splitterPort = 3881 + slot;
    phoneMcpPort = 8881 + slot;
    phone = builtins.elem id (phones.${stead} or [ ]);
    phoneBackend = phoneBackends.${stead}.${id} or "bridge";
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
    else if builtins.any (id: !(bySlot ? ${id})) (phones.${stead} or [ ]) then
      throw "config/moot-members.nix: phones.${stead} names a member ${stead} does not have."
    else
      builtins.attrValues (builtins.mapAttrs (member stead) bySlot);
in
builtins.mapAttrs checked slots
