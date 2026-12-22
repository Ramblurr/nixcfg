let
  ids = map (member: member.id) (import ./moot-members.nix).homestead;
  table = {
    members = {
      "Ramblurr@github" = "casey";
      "viki@passkey" = "viki";
    };
    admins = [ "casey" ];
  };
in
if builtins.all (id: builtins.elem id ids) (builtins.attrValues table.members) then
  table
else
  throw "config/moot-broker-members.nix names a member that config/moot-members.nix does not have."
