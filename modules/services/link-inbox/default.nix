# Receives links from the iPhone Shortcut and appends them to a file in the
# Syncthing inbox. nginx serves it only on the WireGuard address.
{ domain }:
{
  config,
  inputs,
  lib,
  pkgs,
  unstable-pkgs,
  ...
}:
let
  azPkgs = import "${inputs.self}/pkgs" { inherit pkgs unstable-pkgs; };
  inboxDirectory = config.services.syncthing.settings.folders."01_inbox".path;
  port = 8082;
in
{
  _file = ./default.nix;
  services.nginx.virtualHosts."${domain}" = {
    listen = [
      {
        addr = config.az-hosts.gwyn.wgIp;
        port = 80;
      }
    ];
    locations."/".proxyPass = "http://127.0.0.1:${toString port}";
  };
  systemd.services.link-inbox = {
    description = "Receive shared links and append them to the Syncthing inbox";
    wantedBy = [ "multi-user.target" ];
    after = [ "network.target" ];
    environment = {
      LINKS_FILE = "${inboxDirectory}/links.txt";
      PORT = toString port;
    };
    serviceConfig = {
      ExecStart = lib.getExe azPkgs.link-inbox;
      # The Syncthing folders belong to this user.
      User = config.az-username;
      Restart = "on-failure";
      NoNewPrivileges = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
      ReadWritePaths = [ inboxDirectory ];
      # Only nginx on localhost talks to it, and it needs no outgoing connections.
      IPAddressAllow = [ "localhost" ];
      IPAddressDeny = [ "any" ];
    };
  };
}
