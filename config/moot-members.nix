let
  ids = {
    homestead = [
      "casey"
      "viki"
    ];
  };
  member = i: id: {
    inherit id;
    name = "wright-${id}";
    uid = 2101 + i;
    proxyPort = 1057 + i;
    t3Port = 3781 + i;
  };
in
builtins.mapAttrs (
  _: list: builtins.genList (i: member i (builtins.elemAt list i)) (builtins.length list)
) ids
