{
  config,
  inputs,
  pkgs,
  ...
}:
let
  # ActualBudget
  actualBudgetData = "/var/lib/actualbudget";
  actualBudgetModule = import "${inputs.self}/modules/services/actualbudget";

  archiveLuks = "archiveLuks";
  archivePath = "/mnt/archive-disk";
  archiveShareServer = import "${inputs.self}/modules/services/archive-share/server.nix";
  btrfsAuxModule = import "${inputs.self}/modules/hardware/btrfs/aux.nix";
  btrfsLayout = import "${inputs.self}/modules/hardware/btrfs/layout.nix";
  commonBtrfsOptions = import "${inputs.self}/modules/hardware/btrfs/common_options.nix";
  domains = [
    { fqdn = "${config.services.freshrss.virtualHost}"; }
    { fqdn = "www.zweili.ch"; }
    { fqdn = "actual-andreas.zweili.org"; }
    { fqdn = "actual-benjamin.zweili.org"; }
    { fqdn = "actual-eleonore.zweili.org"; }
    { fqdn = "auth.zweili.org"; }
    { fqdn = "search.zweili.org"; }
    { fqdn = "searxng.zweili.org"; }
    { fqdn = "git.zweili.org"; }
  ];

  flakeUpdaterModule = import "${inputs.self}/modules/services/flake-updater";

  # git server
  gitRepoRoot = "/var/lib/git";
  gitServerModule = import "${inputs.self}/modules/services/git-server";

  hddBtrfsOptions = import "${inputs.self}/modules/hardware/btrfs/hdd_options.nix";
  hostname = config.networking.hostName;
  librenmsCertificateModule = import "${inputs.self}/modules/services/librenms-certificate";
  linkInboxModule = import "${inputs.self}/modules/services/link-inbox";
  nixBuilderModule = import "${inputs.self}/modules/services/nix-remote-builder";
  resticClientModule = import "${inputs.self}/modules/services/restic-client";
  rssBridgeDomain = "rss-bridge.vpn.zweili.org";
  rssBridgeModule = import "${inputs.self}/modules/services/rss-bridge";
  syncthingModule = import "${inputs.self}/modules/services/syncthing";
  wireguardHub = import "${inputs.self}/modules/services/wireguard/hub.nix";
in
{
  imports = [
    inputs.nixos-hardware.nixosModules.dell-precision-5530
    "${inputs.self}/modules/hardware/common-x86"
    "${inputs.self}/modules/profiles/management"
    "${inputs.self}/modules/services/blog"
    "${inputs.self}/modules/services/ddclient"
    "${inputs.self}/modules/services/git-server/landing-page.nix"
    "${inputs.self}/modules/services/initrd-ssh"
    "${inputs.self}/modules/services/pihole"
    "${inputs.self}/modules/services/freshrss"
    "${inputs.self}/modules/services/librenms"
    "${inputs.self}/modules/services/nginx-acme-base"
    "${inputs.self}/modules/services/ntp"
    "${inputs.self}/modules/services/search"
    "${inputs.self}/modules/services/snmpd"
    "${inputs.self}/modules/services/zram-swap"
    (actualBudgetModule {
      domain = "actual-andreas.zweili.org";
      name = "andreas";
      port = 5006;
    })
    (actualBudgetModule {
      domain = "actual-eleonore.zweili.org";
      name = "eleonore";
      port = 5007;
    })
    (actualBudgetModule {
      domain = "actual-benjamin.zweili.org";
      name = "benjamin";
      port = 5008;
    })
    (archiveShareServer {
      clients = [ config.az-hosts.capricorn.wgIp ];
      path = archivePath;
    })
    (btrfsAuxModule {
      mountPaths = [
        "/"
        archivePath
      ];
    })
    (btrfsLayout { })
    (nixBuilderModule {
      role = "client";
      offloadByDefault = true;
    })
    (gitServerModule { repoRoot = gitRepoRoot; })
    (linkInboxModule { domain = "links.vpn.zweili.org"; })
    (flakeUpdaterModule { repoRoot = gitRepoRoot; })
    (librenmsCertificateModule { inherit domains; })
    (resticClientModule {
      paths = [
        actualBudgetData
        "/var/lib/authelia-main"
        gitRepoRoot
        config.services.freshrss.dataDir
        config.services.librenms.dataDir
        config.services.zweili-search.stateDir
      ];
      mariadb = true;
      # Before the 03:00 prune.
      resticSchedule = "*-*-* 01:45:00";
    })
    (resticClientModule {
      name = "archive";
      tag = "archive";
      paths = [ archivePath ];
      systemPaths = [ ];
      requireMountpoints = [ archivePath ];
      repository = config.az-storage-box.repository;
      extraResticArgs = config.az-storage-box.extraResticArgs;
      # Matches the server-side units: the quarterly offsite prune needs an exclusive
      # lock, and a long archive backup should wait for it rather than fail and alert.
      retryLock = "30m";
      resticSchedule = "*-*-* 02:30:00";
    })
    "${inputs.self}/modules/services/restic-server"
    (rssBridgeModule {
      domain = rssBridgeDomain;
    })
    (syncthingModule {
      dataRoot = "/var/lib/syncthing";
      exposeWebInterface = true;
    })
    (wireguardHub {
      IP = config.az-hosts."${hostname}".wgIp;
      privateKeyFile = config.age.secrets.wireguardPrivateKey.path;
    })
  ];

  age.secrets.archiveLuksKey = {
    file = "${inputs.self}/scrts/gwyn_archive_luks.key.age";
    mode = "400";
  };
  age.secrets.wireguardPrivateKey.file = "${inputs.self}/scrts/gwyn_wg.key.age";
  boot.initrd.availableKernelModules = [
    "aesni_intel"
    "ahci"
    "cdc_ether"
    "cryptd"
    "nvme"
    "rtsx_pci_sdmmc"
    "r8152"
    "r8153_ecm"
    "sd_mod"
    "sr_mod"
    "usbhid"
    "usb_storage"
    "xhci_pci"
  ];

  boot.initrd.kernelModules = [
    "cdc_ether"
    "dm-snapshot"
    "r8152"
    "r8153_ecm"
    "xhci_pci"
  ];
  boot.extraModulePackages = [ ];
  boot.kernelParams = [
    "rootdelay=10"
    "ip=${
      config.az-hosts."${hostname}".physicalIp
    }::${config.az-hosts.loki.physicalIp}:255.255.255.0:${hostname}:enp58s0u1" # required for ssh at initrd
  ];

  boot.initrd.luks.devices."mainLuks" = {
    allowDiscards = true;
    device = "/dev/nvme0n1p2";
  };

  # Stage 2, not initrd: the root disk is unlocked interactively over initrd ssh, and a
  # second prompt there would also mean a missing USB disk stalls the boot of a headless
  # host. nixpkgs has no option for a non-root LUKS device, so this is the crypttab that
  # systemd-cryptsetup-generator reads. The keyfile lives on the encrypted root.
  # key-slot=1 pins the unlock to the keyfile slot. Without it cryptsetup tries slot 0
  # first, which is the interactive passphrase, and pays a full 1 GiB argon2id run before
  # it fails there. That extra run is what made the unlock miss its device timeout.
  environment.etc.crypttab.text = ''
    ${archiveLuks} UUID=cffc97f9-48e6-48b2-9d90-876f7775a684 ${config.age.secrets.archiveLuksKey.path} luks,nofail,key-slot=1,x-systemd.device-timeout=60
  '';
  # nofail keeps a missing archive disk from blocking boot, which is the whole reason the
  # unlock moved out of initrd. The other half of that trade is that an absent disk leaves
  # this path an empty directory on the root filesystem, so anything reading the archive
  # has to check it is a mountpoint rather than trusting the path to exist.
  fileSystems."${archivePath}" = {
    device = "/dev/mapper/${archiveLuks}";
    fsType = "btrfs";
    neededForBoot = false;
    options = [
      "nofail"
      # 60 s covers USB enumeration and spin-up of a sleeping 8 TB disk. nofail keeps the
      # mount out of the ordering before local-fs.target, so this wait never delays boot.
      "x-systemd.device-timeout=60"
    ]
    ++ hddBtrfsOptions;
  };

  # nofail keeps a missing repo disk from blocking boot; the restic-server module pairs
  # it with RequiresMountsFor so the services fail instead of writing to the root disk.
  fileSystems."/var/lib/restic-server" = {
    fsType = "btrfs";
    label = "resticSSD";
    neededForBoot = false;
    options = [
      "subvol=restic-repo"
      "nofail"
      "x-systemd.device-timeout=10"
    ]
    ++ commonBtrfsOptions;
  };

  # USB address of the ethernet dongle: 0bda:8153
  networking = {
    enableIPv6 = false;
    useDHCP = false;
    defaultGateway = config.az-hosts.loki.physicalIp;
    nameservers = [ "127.0.0.1" ];
    firewall.allowedTCPPorts = [
      80
      443
    ];
    interfaces.enp58s0u1.ipv4.addresses = [
      {
        address = config.az-hosts."${hostname}".physicalIp;
        prefixLength = 24;
      }
    ];
  };

  hardware.nvidia.package = config.boot.kernelPackages.nvidiaPackages.legacy_580;

  services = {
    logind.settings.Login.HandleLidSwitchExternalPower = "ignore";
    mysql.package = pkgs.mariadb_114;
    smartd.devices = [
      { device = "/dev/nvme0n1"; }
    ];
    # Disable the integrated webcam
    udev.extraRules = ''
      ACTION=="add", ATTR{idVendor}=="0c45", ATTR{idProduct}=="671d", RUN="${pkgs.bash}/bin/sh -c 'echo 1 >/sys/\$devpath/remove'"
    '';
  };
}
