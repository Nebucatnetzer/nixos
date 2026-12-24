{
  config,
  inputs,
  pkgs,
  unstable-pkgs,
  ...
}:
let
  azPkgs = import "${inputs.self}/pkgs" { inherit pkgs unstable-pkgs; };
  wifiOffOnEthernet = pkgs.writeShellApplication {
    name = "wifi-off-on-ethernet";
    runtimeInputs = [
      config.networking.networkmanager.package
      pkgs.gnugrep
    ];
    text = ''
      case "$2" in
        up | down) ;;
        *) exit 0 ;;
      esac
      devices=$(nmcli --terse --fields TYPE,STATE device status)
      if grep --quiet --line-regexp 'ethernet:connected' <<<"$devices"; then
        nmcli radio wifi off
      else
        nmcli radio wifi on
      fi
    '';
  };
in
{
  imports = [
    "${inputs.self}/modules/profiles/management"
    "${inputs.self}/modules/programs/adb"
    "${inputs.self}/modules/programs/calibre"
    "${inputs.self}/modules/programs/darktable"
    "${inputs.self}/modules/programs/distrobox"
    "${inputs.self}/modules/programs/droidcam"
    "${inputs.self}/modules/programs/firefox"
    "${inputs.self}/modules/programs/kdeconnect"
    "${inputs.self}/modules/programs/libimobiledevice"
    "${inputs.self}/modules/programs/rapid-photo-downloader"
    "${inputs.self}/modules/programs/signal"
    "${inputs.self}/modules/services/idle-maintenance"
    "${inputs.self}/modules/services/kde"
    "${inputs.self}/modules/services/pipewire"
    "${inputs.self}/modules/services/video-image"
  ];
  networking.networkmanager = {
    enable = true;
    plugins = [
      pkgs.networkmanager-iodine
      pkgs.networkmanager-l2tp
      pkgs.networkmanager-openconnect
      pkgs.networkmanager-openvpn
      pkgs.networkmanager-strongswan
    ];
    dispatcherScripts = [
      { source = "${wifiOffOnEthernet}/bin/wifi-off-on-ethernet"; }
    ];
  };

  users.users."${config.az-username}".extraGroups = [
    config.services.samba.usershares.group
  ];
  services = {
    flatpak.enable = true;
    fwupd.enable = true;
    smartd.notifications.systembus-notify.enable = true;
    udisks2.enable = true;
    # Grant Vial hidraw access to the Cornix keyboard (matches any Vial device)
    udev.extraRules = ''
      KERNEL=="hidraw*", SUBSYSTEM=="hidraw", ATTRS{serial}=="*vial:f64c2b3c*", MODE="0660", GROUP="users", TAG+="uaccess"
    '';
    # Enable the X11 windowing system.
    libinput = {
      enable = true;
      touchpad = {
        accelSpeed = "0.3";
        disableWhileTyping = true;
        scrollMethod = "twofinger";
      };
    };
    samba = {
      enable = true;
      openFirewall = true;
      usershares.enable = true;
    };
    xserver = {
      enable = true;
      serverFlagsSection = ''
        Option "BlankTime" "0"
        Option "StandbyTime" "0"
        Option "SuspendTime" "0"
        Option "OffTime" "0"
      '';
      xkb = {
        layout = "us";
        options = "compose:caps";
      };
    };
  };

  fonts = {
    packages = [
      pkgs._0xpropo
      pkgs._0xproto
      pkgs.dejavu_fonts
      pkgs.gyre-fonts
      pkgs.fira
      pkgs.source-code-pro
      pkgs.source-sans-pro
    ];
  };

  environment = {
    systemPackages = [
      # what I consider to be system packages
      pkgs.adwaita-icon-theme
      pkgs.appimage-run
      pkgs.brightnessctl
      pkgs.networkmanager-openvpn
      pkgs.pavucontrol
      pkgs.pdfgrep
      pkgs.steam-run # FHS runtime for running dynamically-linked binaries
      pkgs.v4l-utils # required for video capture, e.g. Raspberry Pi
      pkgs.vial # configure the Cornix keyboard layout
      pkgs.wally-cli # tool to flash a ZSA keyboard
      unstable-pkgs.zapp # tool to flash Oryx links onto ZSA keyboards

      # moved from the desktop home-manager profile
      azPkgs.az-media
      azPkgs.dap-sync
      azPkgs.download-articles
      azPkgs.download-playlist
      azPkgs.download-video
      azPkgs.download-watch-later
      azPkgs.jdownloader
      azPkgs.org-to-zotero
      azPkgs.play-game
      azPkgs.raiffeisen-csv-cleanup
      azPkgs.sidecar-cleanup
      azPkgs.toggle-keyboard
      azPkgs.video-to-mpv
      azPkgs.watch-playlist
      azPkgs.watch-random-video
      azPkgs.watch-video

      # photography packages
      pkgs.digikam
      pkgs.hugin
      pkgs.tesseract # OCR in Digikam

      pkgs.czkawka
      pkgs.dbeaver-bin
      pkgs.keepassxc
      pkgs.kiwix
      pkgs.libreoffice-qt
      pkgs.lollypop
      pkgs.meld
      pkgs.plezy
      pkgs.remmina
      pkgs.syncthingtray
      pkgs.tagger
      unstable-pkgs.telegram-desktop
      unstable-pkgs.zotero
    ];
  };

  xdg = {
    portal = {
      enable = true;
      xdgOpenUsePortal = true;
      extraPortals = [
        pkgs.xdg-desktop-portal-gtk
        pkgs.kdePackages.xdg-desktop-portal-kde
      ];
    };
  };
}
