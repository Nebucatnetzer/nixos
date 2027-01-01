# YaCy peer. nginx serves the web interface on the WireGuard address and only the P2P paths on the public port.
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
  # Must match the port forward on loki.
  publicPort = 8092;
  upstream = "http://127.0.0.1:${toString port}";
  # YaCy does not download or parse files of these types.
  deniedExtensions = [
    # YaCy defaults
    "apk"
    "dmg"
    "iso"
    # Images
    "bmp"
    "btf"
    "btiff"
    "cur"
    "gif"
    "ico"
    "jpe"
    "jpeg"
    "jpg"
    "png"
    "psd"
    "rle"
    "svg"
    "tf8"
    "tif"
    "tiff"
    "wbmp"
    # SID audio. YaCy adds the other audio types itself.
    "sid"
    # Archives
    "bz2"
    "gz"
    "jar"
    "tar"
    "tbz"
    "tbz2"
    "tgz"
    "txz"
    "xz"
    "zip"
    # FreeMind
    "mm"
  ];
  deniedMimeTypes = [
    # Images
    "image/bmp"
    "image/cursor"
    "image/gif"
    "image/ico"
    "image/jpeg"
    "image/jpg"
    "image/png"
    "image/svg+xml"
    "image/tiff"
    "image/vnd.adobe.photoshop"
    "image/vnd.microsoft.bitmap"
    "image/vnd.microsoft.cursor"
    "image/vnd.microsoft.icon"
    "image/vnd.wap.wbmp"
    "image/x-bmp"
    "image/x-cursor"
    "image/x-icon"
    "image/x-photoshop"
    "image/x-png"
    "image/x-tiff"
    # SID audio
    "audio/prs.sid"
    "audio/psid"
    "audio/sidtune"
    "audio/x-psid"
    "audio/x-sidtune"
    # Archives. applicaton/x-gtar is misspelled in YaCy too.
    "application/bzip2"
    "application/gzip"
    "application/gzip-compressed"
    "application/gzipped"
    "application/java-archive"
    "application/tar"
    "application/vnd.android.package-archive"
    "application/x-bz2"
    "application/x-bzip"
    "application/x-bzip2"
    "application/x-compress"
    "application/x-compressed"
    "application/x-gunzip"
    "application/x-gzip"
    "application/x-stuffit"
    "application/x-tar"
    "application/x-xz"
    "application/x-zip"
    "application/x-zip-compressed"
    "application/zip"
    "applicaton/x-gtar"
    "gzip/document"
    "multipart/x-tar"
    "multipart/x-zip"
    # FreeMind
    "application/freemind"
    "application/x-freemind"
  ];
in
{
  _file = ./default.nix;
  networking.firewall.allowedTCPPorts = [ publicPort ];
  services.nginx = {
    appendHttpConfig = ''
      limit_req_zone $binary_remote_addr zone=yacy_p2p:1m rate=10r/s;
    '';
    virtualHosts."${domain}" = {
      listen = [
        {
          addr = config.az-hosts.gwyn.wgIp;
          port = 80;
        }
      ];
      locations."/".proxyPass = upstream;
    };
    virtualHosts.yacy-p2p = {
      listen = [
        {
          addr = config.az-hosts.gwyn.physicalIp;
          port = publicPort;
        }
      ];
      extraConfig = ''
        limit_req zone=yacy_p2p burst=50 nodelay;
        limit_req_status 429;
        # transferRWI and transferURL send up to 1000 entries in one request.
        client_max_body_size 10m;
      '';
      locations = {
        "/".return = "404";
        # YaCy gets only the matched file name, so a path with .. or ; cannot reach other pages.
        "~ ^/yacy/([A-Za-z]+\\.(?:html|json|xml))$".proxyPass = "${upstream}/yacy/$1$is_args$args";
        "= /solr/select".proxyPass = "${upstream}/solr/select";
      };
    };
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
      # Other peers get this port in the peer list.
      "-Dyacy.publicPort=${toString publicPort}"
      # nginx connects from localhost, so localhost must not skip the admin login.
      "-Dyacy.adminAccountForLocalhost=false"
      "-Dyacy.allowDistributeIndex=true"
      "-Dyacy.allowReceiveIndex=true"
      "-Dyacy.browserPopUpTrigger=false"
      # YaCy must not open ports on the router.
      "-Dyacy.upnp.enabled=false"
      # Above 100 GiB YaCy pauses crawls. Above 120 GiB it deletes index data.
      "-Dyacy.resource.disk.used.autoregulate=true"
      "-Dyacy.resource.disk.used.max.steadystate=102400"
      "-Dyacy.resource.disk.used.max.overshot=122880"
      # Block external XML entities. The RSS, sitemap, SVG and FreeMind parsers of YaCy 1.942 resolve them.
      "-Djavax.xml.accessExternalDTD="
      "-Dyacy.parser.extensions.deny=${lib.concatStringsSep "," deniedExtensions}"
      "-Dyacy.parser.mime.deny=${lib.concatStringsSep "," deniedMimeTypes}"
      # With false, YaCy adds its audio types to both deny lists on each start.
      "-Dyacy.parser.enableAudioTags=false"
    ];
    serviceConfig = import "${inputs.self}/lib/deny-private-networks.nix" // {
      ExecStart = "${lib.getExe azPkgs.yacy} -startup /var/lib/yacy";
      DynamicUser = true;
      StateDirectory = "yacy";
      Restart = "on-failure";
      # The JVM exits with 143 after SIGTERM.
      SuccessExitStatus = 143;
      # Pi-hole and the other services on gwyn get CPU and disk first.
      CPUWeight = 20;
      IOWeight = 20;
      MemoryMax = "8G";

      # Hardening. No MemoryDenyWriteExecute, because the JVM JIT writes code at runtime.
      CapabilityBoundingSet = "";
      LockPersonality = true;
      PrivateDevices = true;
      PrivateUsers = true;
      ProcSubset = "pid";
      ProtectClock = true;
      ProtectControlGroups = true;
      ProtectHome = true;
      ProtectHostname = true;
      ProtectKernelLogs = true;
      ProtectKernelModules = true;
      ProtectKernelTunables = true;
      ProtectProc = "invisible";
      RestrictAddressFamilies = [
        "AF_INET"
        "AF_INET6"
        "AF_UNIX"
      ];
      RestrictNamespaces = true;
      RestrictRealtime = true;
      SystemCallArchitectures = "native";
      SystemCallFilter = [
        "@system-service"
        "~@privileged"
      ];
      UMask = "0077";
    };
  };
}
