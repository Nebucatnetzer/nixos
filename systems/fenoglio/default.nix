{
  config,
  inputs,
  ...
}:
let
  btrfsAuxModule = import "${inputs.self}/modules/hardware/btrfs/aux.nix";
  hostname = config.networking.hostName;
  nixBuilderModule = import "${inputs.self}/modules/services/nix-remote-builder";
  resticClientModule = import "${inputs.self}/modules/services/restic-client";
  syncthingModule = import "${inputs.self}/modules/services/syncthing";
  wireguardClient = import "${inputs.self}/modules/services/wireguard/client.nix";
in
{
  imports = [
    ./hardware.nix
    "${inputs.self}/modules/profiles/management"
    "${inputs.self}/modules/profiles/server"
    "${inputs.self}/modules/services/initrd-ssh"
    "${inputs.self}/modules/services/zram-swap"
    (btrfsAuxModule { })
    (nixBuilderModule { role = "server"; })
    # Before the 03:00 prune on gwyn.
    (resticClientModule { resticSchedule = "*-*-* 01:25:00"; })
    (syncthingModule {
      dataRoot = "/home/${config.az-username}/data";
      exposeWebInterface = true;
    })
    (wireguardClient {
      IP = config.az-hosts."${hostname}".wgIp;
      privateKeyFile = config.age.secrets.wireguardPrivateKey.path;
      # fenoglio sits on the LAN (eno2); don't route 10.7.89.0/24 through the tunnel
      routeLan = false;
      # reach gwyn directly over the LAN instead of hairpinning via the public IP
      hubHost = config.az-hosts.gwyn.physicalIp;
    })
  ];

  age.secrets.wireguardPrivateKey.file = "${inputs.self}/scrts/fenoglio_wg.key.age";

  boot.initrd.availableKernelModules = [
    "e1000e" # onboard NIC, needed for initrd remote-unlock — CONFIRM with `ethtool -i eno2`
  ];

  # static IP in initrd so LUKS can be unlocked remotely over SSH
  boot.kernelParams = [
    "ip=${
      config.az-hosts."${hostname}".physicalIp
    }::${config.az-hosts.loki.physicalIp}:255.255.255.0:${hostname}:eno2"
  ];

  networking = {
    useDHCP = false;
    defaultGateway = config.az-hosts.loki.physicalIp;
    nameservers = [ config.az-hosts.gwyn.physicalIp ]; # pihole runs on gwyn
    interfaces.eno2.ipv4.addresses = [
      {
        address = config.az-hosts."${hostname}".physicalIp;
        prefixLength = 24;
      }
    ];
  };

  services = {
    logind.settings.Login.HandleLidSwitchExternalPower = "ignore";
  };

}
