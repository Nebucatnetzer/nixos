{
  config,
  inputs,
  ...
}:
let
  archivePath = "/mnt/archive-disk";
  archiveShareClient = import "${inputs.self}/modules/services/archive-share/client.nix";
  btrfsAuxModule = import "${inputs.self}/modules/hardware/btrfs/aux.nix";
  hostname = config.networking.hostName;
  nixBuilderModule = import "${inputs.self}/modules/services/nix-remote-builder";
  resticClientModule = import "${inputs.self}/modules/services/restic-client";
  resticColdOffsite = import "${inputs.self}/modules/services/restic-cold-offsite";
  syncthingModule = import "${inputs.self}/modules/services/syncthing";
  usbguardModule = import "${inputs.self}/modules/services/usbguard";
  wireguardClient = import "${inputs.self}/modules/services/wireguard/client.nix";
in
{
  imports = [
    ./hardware.nix
    "${inputs.self}/modules/hardware/dvd"
    "${inputs.self}/modules/profiles/desktop"
    "${inputs.self}/modules/programs/minimoon-sync"
    #     "${inputs.self}/modules/programs/makemkv" (temporarily disabled: upstream download 525)
    "${inputs.self}/modules/services/kanata"
    "${inputs.self}/modules/services/photo-sftp"
    "${inputs.self}/modules/services/zram-swap"
    (archiveShareClient { path = archivePath; })
    (btrfsAuxModule { })
    (nixBuilderModule { role = "client"; })
    # Skips 03:00 and 04:00, when prune and check on gwyn hold an exclusive lock.
    (resticClientModule { resticSchedule = "*-*-* 00..02,05..23:05:00"; })
    (resticColdOffsite {
      inherit archivePath;
      luksUuid = "b4ee4a64-2c54-4bd7-9c00-dce046ab8c30";
    })
    (syncthingModule { dataRoot = "/home/${config.az-username}/data"; })
    (usbguardModule { rulesFile = ./usbguard-rules.conf; })
    (wireguardClient {
      IP = config.az-hosts."${hostname}".wgIp;
      privateKeyFile = config.age.secrets.wireguardPrivateKey.path;
    })
  ];

  age.secrets.wireguardPrivateKey.file = "${inputs.self}/scrts/capricorn_wg.key.age";

  boot.kernelModules = [
    "squashfs"
  ];

  networking.wg-quick.interfaces.wg0.dns = [ config.az-hosts.gwyn.wgIp ];
  services.resolved.enable = true;
  networking.networkmanager.dns = "systemd-resolved";

  hardware.keyboard.zsa.enable = true;

  services.logind.settings.Login.HandleLidSwitch = "suspend";
}
