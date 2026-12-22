host:
{ config, lib, ... }:
{
  modules.services.kagi-search.allowedRemoteIPs = lib.mkIf (host == "ward") [
    "${lib.head config.site.net.svc.hosts4.ward}/32"
  ];
}
