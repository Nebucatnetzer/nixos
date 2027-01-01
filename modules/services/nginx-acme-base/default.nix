{ inputs, ... }:
{
  imports = [
    "${inputs.self}/modules/services/fail2ban"
  ];

  security.acme = {
    acceptTerms = true;
    defaults = {
      email = "admin+acme@zweili.ch";
      # Chrome and Mozilla move away from P-256 certificate keys.
      keyType = "ec384";
    };
  };
  services.nginx = {
    enable = true;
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

      # protectVirtualHost (authelia/nginx.nix) sets authelia_user. Without such a vhost, nginx does not start.
      map $authelia_user $access_log_user {
          "" "-";
          default $authelia_user;
      }
      # The combined format, with the Authelia user instead of the HTTP basic auth user.
      log_format access '$remote_addr - $access_log_user [$time_local] "$request" '
                        '$status $body_bytes_sent "$http_referer" "$http_user_agent"';

      # Send the access log to journald. Errors go to stderr already (services.nginx.logError).
      # The hostname comes before the tag, so journald sets no SYSLOG_IDENTIFIER without nohostname.
      access_log syslog:server=unix:/dev/log,tag=nginx_access,nohostname access;
    '';
    recommendedOptimisation = true;
    recommendedTlsSettings = true;
    # Reject unknown hostnames instead of serving the first vhost alphabetically.
    virtualHosts."_" = {
      default = true;
      rejectSSL = true;
      locations."/".return = "444";
    };
  };
  services.logrotate.settings.nginx.enable = false;

  # Counts every request per client IP, except requests with an Authelia login.
  services.fail2ban.jails.nginx-flood = {
    filter = {
      INCLUDES.before = "common.conf";
      Definition = {
        _daemon = "nginx_access";
        failregex = ''^%(__prefix_line)s<ADDR> - - \['';
        journalmatch = "SYSLOG_IDENTIFIER=nginx_access";
      };
    };
    settings = {
      port = "http,https";
      maxretry = 1000;
      findtime = "5m";
      # fail2ban keeps maxmatches log lines per IP in memory and in the database.
      maxmatches = 1;
    };
  };
}
