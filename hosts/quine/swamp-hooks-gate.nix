{
  pkgs,
  listen,
  upstream,
}:
pkgs.writeText "swamp-hooks-gate.Caddyfile" ''
  {
    admin off
    persist_config off
    auto_https off
    servers {
      protocols h1
    }
  }

  http://:${toString listen.port} {
    bind ${listen.host}
    @github_hook expression `{http.request.orig_uri} == "/hooks/github" && {http.request.method} == "POST" && {http.request.header.Upgrade} == "" && !{http.request.header.Connection}.matches("(?i)upgrade")`
    handle @github_hook {
      request_body {
        max_size 1MB
      }
      reverse_proxy ${upstream}
    }
    handle {
      respond 404
    }
  }
''
