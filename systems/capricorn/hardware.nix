{
  config,
  inputs,
  pkgs,
  ...
}:
let
  btrfsLayout = import "${inputs.self}/modules/hardware/btrfs/layout.nix";
  foxFlss = inputs.fox-flss.packages.${pkgs.stdenv.hostPlatform.system}.default;
  foxFlssWrapper = pkgs.writeShellApplication {
    name = "enable-wwan";
    runtimeInputs = [
      pkgs.networkmanager
    ];
    text = ''
      if [ "$EUID" -ne 0 ]; then
        echo "Please run as root"
        exit
      fi
      mkdir -p /var/log/FoxFlss/Log/
      ${foxFlss}/usr/bin/FoxFlss "$@"
      nmcli radio wwan on
      nmcli connection up yallo
    '';
  };
in
{
  imports = [
    "${inputs.self}/modules/hardware/bluetooth"
    "${inputs.self}/modules/hardware/common-x86"
    (btrfsLayout { })
    ./speaker-corrections
  ];

  # Capricorn is a Dell Latitude 7450 with an Intel Core Ultra 7 165U CPU of generation Meteor Lake.
  boot.initrd.availableKernelModules = [
    "aesni_intel"
    "ahci"
    "cryptd"
    "nvme"
    "rtsx_pci_sdmmc"
    "sd_mod"
    "sr_mod"
    "thunderbolt"
    "usbhid"
    "usb_storage"
    "xhci_pci"
  ];

  # ipu6-drivers does not build on 7.4: https://github.com/intel/ipu6-drivers/issues/478
  boot.kernelPackages = pkgs.linuxPackages_7_3;
  boot.initrd.kernelModules = [
    "i915" # graphics driver (xe was unstable: VCS media engine job timeouts under HW video decode)
    "dm-snapshot"
    "thunderbolt"
  ];
  boot.kernelModules = [
    "v4l2loopback"
  ];
  boot.extraModprobeConfig = ''options v4l2loopback exclusive_caps=1 card_label="Intel MIPI Camera"'';
  boot.extraModulePackages = [
    config.boot.kernelPackages.v4l2loopback
  ];
  boot.resumeDevice = "/dev/mapper/mainLuks";
  boot.kernelParams = [
    "i915.force_probe=7d45"
    "xe.force_probe=!7d45"
    # Hibernation: swapfile on the btrfs inside mainLuks.
    # resume_offset comes from `btrfs inspect-internal map-swapfile -r /swap/swapfile`
    # and must be regenerated if the swapfile is ever recreated or moved.
    "resume_offset=533760"
  ];

  boot.initrd.luks.devices."mainLuks" = {
    allowDiscards = true;
    device = "/dev/nvme0n1p2";
  };

  # Disabling the modem as I currently have no use for it.
  networking.modemmanager.enable = false;

  hardware = {
    cpu.intel.npu.enable = true;
    graphics = {
      extraPackages = [
        pkgs.intel-compute-runtime
        pkgs.intel-media-driver # For Broadwell (2014) or newer processors. LIBVA_DRIVER_NAME=iHD
        pkgs.libvdpau-va-gl
        pkgs.vpl-gpu-rt
      ];
    };
    ipu6 = {
      enable = true;
      platform = "ipu6epmtl";
    };
  };

  environment.systemPackages = [
    foxFlssWrapper
  ];
  # Hibernation is broken on this machine. Disallow it so logind refuses it and KDE hides it.
  systemd.sleep.settings.Sleep = {
    AllowHibernation = "no";
    AllowSuspendThenHibernate = "no";
    AllowHybridSleep = "no";
  };
  # The LPSS I²C controller carrying the touchpad does not survive S4 and cannot
  # be revived by rebinding, so unbind it before the snapshot and re-probe on resume.
  powerManagement.powerDownCommands = ''
    echo 0000:00:15.3 > /sys/bus/pci/drivers/intel-lpss/unbind
  '';
  powerManagement.resumeCommands = ''
    echo 0000:00:15.3 > /sys/bus/pci/drivers/intel-lpss/bind
  '';

  services = {
    fprintd.enable = true;
    smartd.devices = [
      { device = "/dev/nvme0n1"; }
    ];
  };
}
