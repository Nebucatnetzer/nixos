{
  config,
  inputs,
  ...
}:
let
  autheliaNginx = import ./nginx.nix;
  denyPrivateNetworks = import "${inputs.self}/lib/deny-private-networks.nix";
  domain = "auth.zweili.org";
  instance = config.services.authelia.instances.${autheliaNginx.instance};
  smtpPasswordCredential = "smtpPassword";
  stateDirectory = "/var/lib/authelia-${autheliaNginx.instance}";
in
{
  imports = [
    "${inputs.self}/modules/services/fail2ban"
    "${inputs.self}/modules/services/nginx-acme-base"
  ];

  # systemd LoadCredential reads these as root, so the default 0400 is enough.
  age.secrets.autheliaJwtSecret.file = "${inputs.secrets}/authelia_jwt_secret.age";
  age.secrets.autheliaSessionSecret.file = "${inputs.secrets}/authelia_session_secret.age";
  age.secrets.autheliaStorageKey.file = "${inputs.secrets}/authelia_storage_key.age";
  age.secrets.autheliaUsers = {
    file = "${inputs.secrets}/authelia_users.yml.age";
    mode = "400";
    owner = instance.user;
    group = instance.group;
  };

  services.authelia.instances.${autheliaNginx.instance} = {
    enable = true;
    environmentVariables.AUTHELIA_NOTIFIER_SMTP_PASSWORD_FILE = "%d/${smtpPasswordCredential}";
    secrets = {
      jwtSecretFile = config.age.secrets.autheliaJwtSecret.path;
      sessionSecretFile = config.age.secrets.autheliaSessionSecret.path;
      storageEncryptionKeyFile = config.age.secrets.autheliaStorageKey.path;
    };
    settings = {
      server.address = "tcp://127.0.0.1:${toString autheliaNginx.port}/";
      # Only the session cookie counts. A failed Authorization header ends the check before it.
      server.endpoints.authz.auth-request = {
        implementation = "AuthRequest";
        authn_strategies = [ { name = "CookieSession"; } ];
      };
      log.level = "info";
      totp.issuer = "zweili.org";
      authentication_backend = {
        # The users file is a read-only agenix secret.
        password_reset.disable = true;
        file.path = config.age.secrets.autheliaUsers.path;
      };
      # The modules that own a protected vhost add its rule.
      access_control.default_policy = "deny";
      session = {
        expiration = "48h";
        inactivity = "48h";
        cookies = [
          {
            domain = "zweili.org";
            authelia_url = "https://${domain}";
          }
        ];
      };
      storage.local.path = "${stateDirectory}/db.sqlite3";
      notifier.smtp = {
        address = "submissions://mail.infomaniak.com";
        username = "admin@zweili.ch";
        sender = "Authelia <admin@zweili.ch>";
      };
    };
  };

  systemd.services."authelia-${autheliaNginx.instance}" = {
    # Authelia reads the users file only at start.
    restartTriggers = [ config.age.secrets.autheliaUsers.file ];
    serviceConfig = denyPrivateNetworks // {
      # The module passes only its own secrets as credentials.
      LoadCredential = [ "${smtpPasswordCredential}:${config.age.secrets.mailPassword.path}" ];
    };
  };

  services.fail2ban.jails.authelia = {
    filter.Definition = {
      # The JSON keys are sorted. remote_ip comes right before the last key, time.
      failregex = ''"level":"error",.*"msg":"Unsuccessful \S+ authentication attempt by user .*","remote_ip":"<ADDR>","time":"[^"]*"}$'';
      journalmatch = "_SYSTEMD_UNIT=authelia-${autheliaNginx.instance}.service";
    };
    settings = {
      port = "http,https";
      maxretry = 5;
    };
  };

  services.nginx.virtualHosts.${domain} = {
    enableACME = true;
    forceSSL = true;
    locations."/" = {
      proxyPass = "http://127.0.0.1:${toString autheliaNginx.port}";
      # Authelia uses the first X-Forwarded-For entry, so the client must not add one.
      recommendedProxySettings = false;
      extraConfig = ''
        proxy_set_header Host $host;
        proxy_set_header X-Real-IP $remote_addr;
        proxy_set_header X-Forwarded-For $remote_addr;
        proxy_set_header X-Forwarded-Proto $scheme;
        proxy_set_header X-Forwarded-Host $host;
        proxy_set_header X-Forwarded-Server $hostname;
      '';
    };
  };
}
