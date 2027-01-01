let
  port = 9091;
in
{
  instance = "main";
  inherit port;

  # Merge into services.nginx.virtualHosts.<name> to require an Authelia login.
  protectVirtualHost = {
    locations."/internal/authelia/authz" = {
      proxyPass = "http://127.0.0.1:${toString port}/api/authz/auth-request";
      extraConfig = ''
        internal;
        proxy_set_header X-Original-Method $request_method;
        proxy_set_header X-Original-URL $scheme://$host$request_uri;
        proxy_set_header Content-Length "";
        proxy_set_header Connection "";
        proxy_pass_request_body off;
      '';
    };
    extraConfig = ''
      auth_request /internal/authelia/authz;
      auth_request_set $authelia_redirect $upstream_http_location;
      auth_request_set $authelia_user $upstream_http_remote_user;
      error_page 401 =302 $authelia_redirect;
    '';
  };
}
