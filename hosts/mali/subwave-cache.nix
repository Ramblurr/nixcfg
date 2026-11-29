let
  cacheDir = "/mnt/fast/services/subwave-cache";
in
{
  modules.zfs.datasets.properties."fast/services/subwave-cache" = {
    mountpoint = cacheDir;
    atime = "off";
    compression = "lz4";
    "com.sun:auto-snapshot" = "false";
  };

  systemd.tmpfiles.rules = map (dir: "d ${dir} 0775 2000 2000 - -") [
    cacheDir
    "${cacheDir}/stems"
    "${cacheDir}/transitions"
    "${cacheDir}/analyze-tmp"
  ];
}
