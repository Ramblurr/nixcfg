{
  config,
  lib,
  ...
}:
{

  sops.secrets = {
    maddy-smtp-password-home = { };
    maddy-smtp-username-home = { };
    maddy-smtp-password-work = { };
    maddy-smtp-username-work = { };
  };
  sops.templates.maddy-smtp-relay = {
    mode = "0400";
    content = ''
      SMTP_DOMAIN=${config.repo.secrets.global.domain.home}
      SMTP_PASSWORD=${config.sops.placeholder.maddy-smtp-password-home}
      SMTP_PORT=465
      SMTP_SERVER=smtp.eu.mailgun.org
      SMTP_USERNAME=${config.sops.placeholder.maddy-smtp-username-home}
      SMTP_DOMAIN_WORK=${config.repo.secrets.global.domain.work}
      SMTP_PASSWORD_WORK=${config.sops.placeholder.maddy-smtp-password-work}
      SMTP_PORT_WORK=465
      SMTP_SERVER_WORK=smtp.eu.mailgun.org
      SMTP_USERNAME_WORK=${config.sops.placeholder.maddy-smtp-username-work}
    '';
  };
  containers.maddy = {
    fleet.purpose = "SMTP relay for site mail, home and work domains through Mailgun";
    autoStart = true;
    ephemeral = true;
    privateNetwork = true;
    hostAddress = "10.5.0.1";
    localAddress = config.repo.secrets.global.email.siteRelay;
    bindMounts."/var/run/secrets/maddy-env".hostPath = config.sops.templates.maddy-smtp-relay.path;
    config = _: {
      system.stateVersion = "24.11";
      networking = {
        useHostResolvConf = lib.mkForce false;
        firewall = {
          #enable = true;
          allowedTCPPorts = [ 25 ];
        };
      };
      services.resolved.enable = true;
      services.maddy = {
        enable = true;
        hostname = "{env:SMTP_DOMAIN}";
        primaryDomain = "{env:SMTP_DOMAIN}";
        tls.loader = "off";

        secrets = [
          "/var/run/secrets/maddy-env"
        ];

        config = ''
          state_dir /run/maddy/state
          runtime_dir /run/maddy/run
          openmetrics tcp://0.0.0.0:8080 { }

          smtp tcp://0.0.0.0:25 {
              debug true
              io_debug true
              source {env:SMTP_DOMAIN} {
                  default_destination {
                    deliver_to &remote_queue
                  }
              }
              source {env:SMTP_DOMAIN_WORK} {
                  default_destination {
                    deliver_to &remote_queue_work
                  }
              }
              default_source {
                  reject 521 5.0.0 "Domain not local"
              }
          }

          target.queue remote_queue {
              debug true
              target &remote_smtp
          }

          target.smtp remote_smtp {
              debug true
              attempt_starttls yes
              require_tls yes
              auth plain {env:SMTP_USERNAME} {env:SMTP_PASSWORD}
              targets tls://{env:SMTP_SERVER}:{env:SMTP_PORT}
          }

          target.queue remote_queue_work {
              debug true
              target &remote_smtp_work
          }

          target.smtp remote_smtp_work {
              debug true
              attempt_starttls yes
              require_tls yes
              auth plain {env:SMTP_USERNAME_WORK} {env:SMTP_PASSWORD_WORK}
              targets tls://{env:SMTP_SERVER_WORK}:{env:SMTP_PORT_WORK}
          }
        '';
      };
    };
  };
}
