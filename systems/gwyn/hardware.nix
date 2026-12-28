{
  config,
  inputs,
  pkgs,
  ...
}:
let
  btrfsLayout = import "${inputs.self}/modules/hardware/btrfs/layout.nix";
in
{
  imports = [
    inputs.nixos-hardware.nixosModules.dell-precision-5530
    "${inputs.self}/modules/hardware/common-x86"
    (btrfsLayout { })
  ];

  boot.initrd.availableKernelModules = [
    "aesni_intel"
    "ahci"
    "cryptd"
    "nvme"
    "rtsx_pci_sdmmc"
    "sd_mod"
    "sr_mod"
    "usbhid"
    "usb_storage"
    "xhci_pci"
  ];

  boot.initrd.kernelModules = [
    "dm-snapshot"
  ];
  boot.extraModulePackages = [ ];

  boot.initrd.luks.devices."mainLuks" = {
    allowDiscards = true;
    device = "/dev/nvme0n1p2";
  };

  hardware.nvidia.package = config.boot.kernelPackages.nvidiaPackages.legacy_580;

  services = {
    smartd.devices = [
      { device = "/dev/nvme0n1"; }
    ];
    # Disable the integrated webcam
    udev.extraRules = ''
      ACTION=="add", ATTR{idVendor}=="0c45", ATTR{idProduct}=="671d", RUN="${pkgs.bash}/bin/sh -c 'echo 1 >/sys/\$devpath/remove'"
    '';
  };
}
