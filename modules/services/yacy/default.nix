# YaCy peer that only connects out. nginx serves it only on the WireGuard address.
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
  # Pi-hole uses 8090, the YaCy default.
  port = 8091;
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
  systemd.services.yacy = {
    description = "YaCy web crawler and search engine";
    wantedBy = [ "multi-user.target" ];
    after = [ "network.target" ];
    # YaCy writes every -Dyacy.<key> over its yacy.conf on each start.
    environment.JDK_JAVA_OPTIONS = lib.concatStringsSep " " [
      # The javastart_Xmx setting in the web UI has no effect, because startYACY.sh is not used.
      "-Xmx4g"
      "-Dyacy.host=127.0.0.1"
      "-Dyacy.port=${toString port}"
      # nginx connects from localhost, so localhost must not skip the admin login.
      "-Dyacy.adminAccountForLocalhost=false"
      # Send index data to other peers, but do not accept any. Other peers cannot reach this one.
      "-Dyacy.allowDistributeIndex=true"
      "-Dyacy.allowReceiveIndex=false"
      "-Dyacy.browserPopUpTrigger=false"
      # Block external XML entities. YaCy 1.942 still parses crawled SVG and FreeMind files without this (CVE-2026-82880).
      "-Djavax.xml.accessExternalDTD="
    ];
    serviceConfig = import "${inputs.self}/lib/deny-private-networks.nix" // {
      ExecStart = "${lib.getExe azPkgs.yacy} -startup /var/lib/yacy";
      DynamicUser = true;
      StateDirectory = "yacy";
      Restart = "on-failure";
      # The JVM exits with 143 after SIGTERM.
      SuccessExitStatus = 143;
    };
  };
}
