{
  pkgs,
  unstable-pkgs,
}:
let
  inherit (unstable-pkgs) yt-dlp;
  hosts = import ../modules/misc/hosts/hosts.nix;
  mediaPaths = import ./mediaPaths.nix;
in
rec {
  az-emacs = pkgs.callPackage ./az-emacs {
    inherit unstable-pkgs;
    emacsDir = ../modules/home-manager/programs/emacs;
  };
  az-media =
    pkgs.lib.meta.addMetaAttrs
      {
        description = "Open four shuffled mpv instances for ambient video playback";
        license = pkgs.lib.licenses.gpl3Plus;
        mainProgram = "az-media";
        platforms = pkgs.lib.platforms.linux;
      }
      (
        pkgs.writeShellScriptBin "az-media" ''
          videos="videos"
          directory="''${1:-videos}"
          for i in $(seq 1 4);
          do
              mpv --shuffle --mute=yes "${mediaPaths.variousVideos}/$directory/" &
          done
        ''
      );
  custom-mpv = pkgs.callPackage ./mpv { };
  dap-sync = pkgs.callPackage ./dap-sync { };
  darktable-dimmed = pkgs.callPackage ./dimmed-launcher {
    package = unstable-pkgs.darktable;
    binaryName = "darktable";
    preLaunch = darktable-purge-missing;
  };
  darktable-purge-missing = pkgs.callPackage ./darktable-purge-missing {
    darktable = unstable-pkgs.darktable;
  };
  darktable-upstream =
    let
      releaseVersion = "5.7.0";
    in
    unstable-pkgs.darktable.overrideAttrs (old: {
      version = "${releaseVersion}-unstable-2026-12-19";
      src = unstable-pkgs.fetchFromGitHub {
        owner = "darktable-org";
        repo = "darktable";
        rev = "d6d030cac99d3ecb736b816077af5dedddcf5a7c";
        fetchSubmodules = true;
        hash = "sha256-p6NatpdASKogd/GpYRgPDGRnWwrHuANizQqIW/fxAsg=";
      };
      buildInputs = old.buildInputs ++ [ unstable-pkgs.libarchive ];
      # Without .git, darktable reports "unknown-version".
      cmakeFlags = old.cmakeFlags ++ [ "-DPROJECT_VERSION=${releaseVersion}" ];
      preVersionCheck = "version=${releaseVersion}";
    });
  date-to-filename = pkgs.callPackage ./date-to-filename { };
  denote-rename = pkgs.callPackage ./denote-rename { };
  download-articles = pkgs.callPackage ./download-articles { };
  download-playlist = unstable-pkgs.callPackage ./download-videos/playlist.nix {
    inherit mediaPaths;
  };
  download-video = unstable-pkgs.callPackage ./download-videos/video.nix { inherit mediaPaths; };
  download-watch-later = unstable-pkgs.callPackage ./download-videos/watch-later.nix {
    inherit mediaPaths;
  };
  dptfxtract = pkgs.callPackage ./dptfxtract { };
  jdownloader = pkgs.callPackage ./jdownloader { inherit mediaPaths; };
  link-inbox = pkgs.callPackage ./link-inbox { };
  minimoon-sync-server = pkgs.callPackage ./minimoon-sync-server { };
  org-to-zotero = pkgs.callPackage ./org-to-zotero { };
  play-game = pkgs.callPackage ./play-game { };
  qudedup-extract-tool = pkgs.callPackage ./qudedup-extract-tool { };
  raiffeisen-csv-cleanup = pkgs.callPackage ./raiffeisen-csv-cleanup { };
  rebuild = pkgs.callPackage ./rebuild { builderHost = hosts.fenoglio.wgIp; };
  sidecar-cleanup = pkgs.callPackage ./sidecar-cleanup { };
  swiss-qr-bill-decoder = pkgs.callPackage ./swiss-qr-bill-decoder { };
  toggle-keyboard = pkgs.callPackage ./toggle-keyboard { };
  unlock-luks = pkgs.callPackage ./unlock-luks { };
  update-file-dates = pkgs.callPackage ./update-file-dates { };
  update-hosts = pkgs.callPackage ./update-hosts { };
  video-to-mpv = pkgs.callPackage ./video-to-mpv {
    inherit yt-dlp;
    mpv = custom-mpv;
  };
  watch-playlist = pkgs.callPackage ./watch-playlist {
    mpv = custom-mpv;
    inherit mediaPaths;
  };
  watch-random-video = pkgs.callPackage ./watch-random-video {
    mpv = custom-mpv;
    inherit mediaPaths;
  };
  watch-video = pkgs.callPackage ./watch-video {
    mpv = custom-mpv;
    inherit mediaPaths;
  };
  win32yank = pkgs.callPackage ./win32yank { inherit (pkgs) pkgsCross; };
  yacy = pkgs.callPackage ./yacy { };
  zotero-mcp = pkgs.callPackage ./zotero-mcp { };
  container-updates = pkgs.callPackage ./container-updates { };
  dry-build-all = pkgs.callPackage ./dry-build-all { };
  fingerprint-fix = pkgs.callPackage ./fingerprint-fix { };
  format-disk = pkgs.callPackage ./format-disk { };
  install-home-manager = pkgs.callPackage ./install-home-manager { };
  mount-btrfs-partitions = pkgs.callPackage ./mount-btrfs-partitions { };
  rename-partitions = pkgs.callPackage ./rename-partitions { };
  run-command = pkgs.callPackage ./run-command { };
  test-build = pkgs.callPackage ./test-build { };
  unmount-btrfs-partitions = pkgs.callPackage ./unmount-btrfs-partitions { };
}
