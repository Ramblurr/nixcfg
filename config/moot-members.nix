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
  browsers = {
    homestead = [ "casey" ];
  };
  member =
    stead: id: slot:
    let
      phone = builtins.elem id (phones.${stead} or [ ]);
      browser = builtins.elem id (browsers.${stead} or [ ]);
    in
    {
      inherit id;
      name = "wright-${id}";
      bank = "mycroft-${id}";
      uid = 2101 + slot;
      proxyPort = 1057 + slot;
      t3Port = 3781 + slot;
      splitterPort = 3881 + slot;
      phoneMcpPort = 8881 + slot;
      inherit phone browser;
      phoneBootstrap = phone;
      backgroundPromptsSha256 =
        if phone then "497a389c27f97b5179141e6d551eeb539cf9fa6030e62895a6f8a473dcc05d7d" else null;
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
    else if builtins.any (id: !(bySlot ? ${id})) (browsers.${stead} or [ ]) then
      throw "config/moot-members.nix: browsers.${stead} names a member ${stead} does not have."
    else
      builtins.attrValues (builtins.mapAttrs (member stead) bySlot);
in
builtins.mapAttrs checked slots
