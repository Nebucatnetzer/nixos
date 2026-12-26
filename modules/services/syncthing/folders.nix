# Syncthing folders, keyed by label. path is relative to the host's dataRoot and
# defaults to the label. homePath is relative to the home directory instead.
# devices are hosts.nix keys.
{
  "01_inbox" = {
    id = "vhhhp-fgvts";
    devices = [
      "capricorn"
      "fenoglio"
      "flunder"
      "groeibschi"
      "gwyn"
      "red"
    ];
  };
  "02_projects" = {
    id = "dyzv4-c5i79";
    devices = [
      "capricorn"
      "fenoglio"
      "flunder"
      "groeibschi"
      "gwyn"
    ];
  };
  "03_notes" = {
    id = "b24il-hvijp";
    devices = [
      "capricorn"
      "fenoglio"
      "flunder"
      "groeibschi"
      "gwyn"
      "red"
    ];
  };
  "40_reading" = {
    id = "40_reading";
    devices = [
      "capricorn"
      "flunder"
      "groeibschi"
    ];
  };
  "99_archive" = {
    id = "eniad-xcj5j";
    devices = [
      "capricorn"
      "fenoglio"
      "gwyn"
    ];
  };
  darktable = {
    id = "darktable";
    path = "98_applications/darktable";
    devices = [
      "capricorn"
      "gwyn"
    ];
    ignorePatterns = [
      # The lock files hold the PID of the running darktable.
      "*.lock"
      # darktable writes each snapshot to a -tmp- file and then renames it.
      "*.db-tmp-*"
      # Must match home.file in modules/programs/darktable/default.nix.
      "/darktablerc"
      "/luarc"
      "/color/out/SaalDigital_PhotoPrints_matte.icc"
    ];
  };
  keepass = {
    id = "drhic-3jmuj";
    path = "98_applications/keepass";
    devices = [
      "capricorn"
      "flunder"
      "groeibschi"
      "gwyn"
    ];
  };
  org = {
    id = "org";
    path = "98_applications/org";
    devices = [
      "capricorn"
      "fenoglio"
      "gwyn"
      "red"
    ];
  };
  zotero = {
    id = "xd2p4-ur6jl";
    path = "98_applications/zotero";
    devices = [
      "capricorn"
      "gwyn"
      "red"
    ];
  };
}
