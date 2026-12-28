{
  config,
  inputs,
  lib,
  ...
}:
let
  autheliaNginx = import "${inputs.self}/modules/services/authelia/nginx.nix";
  botBlockRegex = import "${inputs.self}/lib/nginx-bot-block.nix";
  denyPrivateNetworks = import "${inputs.self}/lib/deny-private-networks.nix";
  mariadbTuning = import ./mariadb-tuning.nix;
in
{
  imports = [
    "${inputs.self}/modules/services/authelia"
  ];

  age.secrets.freshrss_db_pass = {
    file = "${inputs.self}/scrts/freshrss_db_pass.age";
    mode = "600";
    owner = config.services.freshrss.user;
    group = config.services.freshrss.user;
  };
  age.secrets.freshrss_user_pass = {
    file = "${inputs.self}/scrts/freshrss_user_pass.age";
    mode = "600";
    owner = config.services.freshrss.user;
    group = config.services.freshrss.user;
  };

  security.acme = {
    acceptTerms = true;
    defaults.email = "admin+acme@zweili.ch";
  };

  # The updater fetches the feeds, the pool serves the web interface.
  systemd.services.freshrss-updater.serviceConfig = denyPrivateNetworks;
  systemd.services.phpfpm-freshrss.serviceConfig = denyPrivateNetworks;

  services.snmpd.configText = ''
    # monitor php
    proc .php-fpm-wrappe
  '';
  services = {
    authelia.instances.${autheliaNginx.instance}.settings.access_control.rules = [
      {
        domain = "rss.zweili.org";
        policy = "two_factor";
        subject = [
          "group:admin"
          "user:andreas"
          "user:gecko"
        ];
      }
    ];
    freshrss = {
      enable = true;
      baseUrl = "https://rss.zweili.org";
      database = {
        passFile = config.age.secrets.freshrss_db_pass.path;
        port = 3306;
        type = "mysql";
      };
      defaultUser = "thedoctor";
      passwordFile = config.age.secrets.freshrss_user_pass.path;
      virtualHost = "rss.zweili.org";
    };
    mysql = {
      enable = true;
      ensureUsers = [
        {
          name = "freshrss";
          ensurePermissions = {
            "freshrss.*" = "ALL PRIVILEGES";
          };
        }
      ];
      initialDatabases = [ { name = "freshrss"; } ];
      settings = {
        mysqld = mariadbTuning;
      };
    };
    nginx = {
      appendHttpConfig = ''
        # Disable embedding as a frame
        add_header X-Frame-Options DENY;

        # Login requests get the client IP as key. All other requests get an empty key,
        # which limit_req does not count.
        # The web form posts to ?c=auth&a=login or a=formLogin. PHP decodes %XX and uses
        # the last duplicate argument, so match "login" anywhere and limit every POST with %.
        map "$request_method:$uri?$args" $freshrss_login_limit_key {
          "~^[A-Z]+:/api/greader\.php/accounts/ClientLogin" $binary_remote_addr;
          "~*^POST:[^?]*\?.*(login|%)" $binary_remote_addr;
          default "";
        }
        limit_req_zone $freshrss_login_limit_key zone=freshrss_login:1m rate=1r/m;
      '';
      commonHttpConfig = ''
        # Add HSTS header with.
        # Adding this header to HTTP requests is discouraged
        map $scheme $hsts_header {
            https   "max-age=63072000; includeSubdomains;";
        }
        add_header Strict-Transport-Security $hsts_header;

        # Enable CSP for your services.
        #add_header Content-Security-Policy "script-src 'self'; object-src 'none'; base-uri 'none';" always;

        # Minimize information leaked to other domains
        add_header 'Referrer-Policy' 'origin-when-cross-origin';

        # Prevent injection of code in other mime types (XSS Attacks)
        add_header X-Content-Type-Options nosniff;

        # Enable XSS protection of the browser.
        # May be unnecessary when CSP is configured properly (see above)
        add_header X-XSS-Protection "1; mode=block";

        # This might create errors
        proxy_cookie_path / "/; secure; HttpOnly; SameSite=strict";
      '';
      recommendedOptimisation = true;
      recommendedTlsSettings = true;
      virtualHosts."rss.zweili.org" = lib.mkMerge [
        autheliaNginx.protectVirtualHost
        {
          enableACME = true;
          forceSSL = true;
          extraConfig = ''
            if ($http_user_agent ~* "${botBlockRegex}") { return 403; }
            limit_req zone=freshrss_login burst=5 nodelay;
            limit_req_status 429;
          '';
        }
      ];
    };
  };
}
