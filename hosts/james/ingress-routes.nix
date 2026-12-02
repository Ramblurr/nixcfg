{ config }:
let
  inherit (config.repo.secrets.global.domain)
    be
    caseylink
    et
    family
    home
    moot
    ov
    partner
    tailnet
    work
    work2
    ;
  caseyLink = config.repo.secrets.global.domain."casey.link";
  localBaseDomains = [
    "data-star.guide"
    "stardustdb.guide"
    work
    work2
    caseylink
    caseyLink
    partner
    ov
    be
    et
    family
  ];
in
{
  # James HAProxy selects these public hostnames for TLS passthrough to Dewey.
  # Dewey Caddy terminates TLS and proxies each route to its registered upstream.
  deweyServices = [
    "ci.${work}"
    "dav.${home}"
    "home.${home}"
    "books.${home}"
    "audiobookshelf.${home}"
    "requests.${home}"
    "photos.${home}"
    "files.${home}"
    "data.${home}"
    "euro-office.${home}"
    "clients.${work}"
    "matrix.${work}"
    "data.${work}"
  ];

  t3HookHosts = {
    quine = "quine.${tailnet}:8443";
  };

  swampHookHosts = {
    quine = "quine.${tailnet}:8446";
  };

  thingsteadServices = [
    moot
    ".${moot}"
  ];

  localServices = builtins.concatMap (domain: [
    domain
    ".${domain}"
  ]) localBaseDomains;

  haproxyBackends = {
    dewey = {
      host = "dewey.prim.${home}";
      port = 443;
    };
    thingstead = {
      host = "thingstead.mgmt.${home}";
      port = 443;
    };
    local = {
      host = "127.0.0.1";
      port = 8443;
    };
  };
}
