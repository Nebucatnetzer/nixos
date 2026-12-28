{ inputs, ... }:
let
  btrfsLayout = import "${inputs.self}/modules/hardware/btrfs/layout.nix";
in
{
  imports = [
    "${inputs.self}/modules/hardware/common-x86"
    (btrfsLayout { })
  ];

  boot.initrd.availableKernelModules = [
    "xhci_pci"
    "ahci"
    "nvme"
    "usb_storage"
    "sd_mod"
    "rtsx_pci_sdmmc"
  ];

  boot.initrd.luks.devices."mainLuks" = {
    allowDiscards = true;
    device = "/dev/disk/by-uuid/d3219e7e-680a-4657-aeca-0e2619575140";
  };

  services.smartd.devices = [
    { device = "/dev/nvme0n1"; }
  ];
}
