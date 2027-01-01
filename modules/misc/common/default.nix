{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
let
  inherit (pkgs.stdenv.hostPlatform) system;
  GiB = 1024 * 1024 * 1024;
in
{
  # The rough location
  location = {
    latitude = 46.948;
    longitude = 7.447;
  };

  # Set your time zone.
  time.timeZone = "Europe/Zurich";
  services.timesyncd.enable = true;

  services.nscd.enableNsncd = true;
  # Disable unused packages
  services.speechd.enable = lib.mkForce false;
  services.orca.enable = false;

  networking = {
    domain = "vpn.zweili.org";
    enableIPv6 = false;
    firewall = {
      allowPing = true;
      allowedTCPPorts = [ 22 ];
    };
    hosts = {
      "${config.az-hosts.ap.physicalIp}" = [ "${config.az-hosts.ap.fqdn}" ];
      "${config.az-hosts.capricorn.wgIp}" = [ "${config.az-hosts.capricorn.wgFqdn}" ];
      "${config.az-hosts.fenoglio.wgIp}" = [ "${config.az-hosts.fenoglio.wgFqdn}" ];
      "${config.az-hosts.flunder.wgIp}" = [ "${config.az-hosts.flunder.wgFqdn}" ];
      "${config.az-hosts.groeibschi.wgIp}" = [ "${config.az-hosts.groeibschi.wgFqdn}" ];
      "${config.az-hosts.gwyn.wgIp}" = [ "${config.az-hosts.gwyn.wgFqdn}" ];
      "${config.az-hosts.loki.physicalIp}" = [ "${config.az-hosts.loki.fqdn}" ];
      "${config.az-hosts.kvm.physicalIp}" = [ "${config.az-hosts.kvm.fqdn}" ];
      "${config.az-hosts.yggdrasil.physicalIp}" = [ "${config.az-hosts.yggdrasil.fqdn}" ];
    };
    timeServers = [
      "ch.pool.ntp.org"
    ];
  };

  hardware = {
    enableRedistributableFirmware = true;
    block.scheduler = {
      "mmcblk[0-9]*" = "bfq";
      "nvme[0-9]*" = "kyber";
    };
  };

  # required in order to have apropos and whatis working
  programs.mosh.enable = true;
  programs.ssh.startAgent = true;
  services = {
    openssh = {
      enable = true;
      settings = {
        PermitRootLogin = "no";
        PasswordAuthentication = false;
        KbdInteractiveAuthentication = false;
      };
      extraConfig = ''
        AllowTcpForwarding yes
        X11Forwarding no
        AllowAgentForwarding no
        AllowStreamLocalForwarding no
        AuthenticationMethods publickey
      '';
    };
  };

  # Select internationalisation properties.
  i18n = {
    defaultLocale = "en_US.UTF-8";
    extraLocaleSettings = {
      LC_NUMERIC = "de_CH.UTF-8";
      LC_TIME = "en_IE.UTF-8";
      LC_MONETARY = "de_CH.UTF-8";
      LC_PAPER = "en_IE.UTF-8";
      LC_TELEPHONE = "de_CH.UTF-8";
      LC_MEASUREMENT = "en_IE.UTF-8";
    };
  };
  # identity.txt decrypts inputs.secrets, the host key decrypts scrts/.
  age.identityPaths = [
    "/var/lib/age/identity.txt"
    "/etc/ssh/ssh_host_ed25519_key"
  ];

  # earlySetup and consoleMode are for typing the LUKS passphrase on the local screen.
  boot.loader.systemd-boot.consoleMode = "1";
  console = {
    earlySetup = true;
    font = "Lat2-Terminus16";
    keyMap = "us";
  };

  # Builds the whatis database for apropos and man -k.
  documentation.man.cache.enable = true;

  environment = {
    variables = {
      EDITOR = "vim";
      VISUAL = "vim";
    };
    shellAliases = {
      btm = "btm --theme nord-light";
      sudo = "sudo ";
    };
    systemPackages = [
      inputs.agenix.packages.${system}.default
      pkgs.bottom
      pkgs.highlight
      pkgs.killall
      pkgs.man-pages
      pkgs.ncdu
      pkgs.nmon
      pkgs.pciutils # lspci
      pkgs.usbutils # lsusb
      pkgs.tree
      pkgs.unzip
      pkgs.vim
      pkgs.wget
    ];
  };
  # Disable the root user
  users.users.root.hashedPassword = "!";
  # Define a user account. Don't forget to set a password with `passwd`.
  users.groups.${config.az-username} = {
    gid = 1000;
    members = [
      config.az-username
    ];
  };
  users.users.${config.az-username} = {
    isNormalUser = true;
    initialPassword = "password";
    extraGroups = [
      "wheel"
      "networkmanager"
    ];
    openssh.authorizedKeys.keys = [
      "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABgQCR+JXNHSAEQamn2QiaKV0vejCPy6OmzOePXoaQF6CEknXyvBO4j7+qpgZ5RAhe7ups8xZrEpBKdtxRMf7OdQQEXg1PLlfWZSJTC8EGu1TbMltbwwHizgsK/15LkDhJ0Gk/GFz9O9GvGqjizik8Kvvqz8XWY0tEtYs5Riq8bB5D5Ctwl10iultqnIQkdaX0bNa/2X57XKeutWdbqhuSC/C7awC1aVDIdfy1BNT3weHhQhFVAeAlH7Fy4rx3gYPclICfzu27lulLeXKJj9F+NdeY84zEy7E8IkE7eqdo1zfdJJpXSIh3FqekWen5njzWJsXqZCa2Ynk1poK/Rv/ti+ySE+4XicyXp0VJM8fDz6iUI0S/pjumHwzpoN9CeNe5PDK3Y7iQzSlO9REvkj/+v7r2s6XKslk9B7hTKunvH5JgHlIeYymzXb4r2LggNrP/1KUgNk1Ztu+s1c5onXYfBNul1iQOFU3+kgTk8Oh/UFK3FA0dYeWrOLA02TdH2S7U6yE= andreas@gwyn"

      "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQDxBun0BYQaz/WjiP+g5+Hs9/JZnWAuLTpTVYgx/9shJwKS5Zu9K3I115DYOro/lpu0AMeeJca5We2AICcxYcM0lIZvsJqfOnFOHFjgmHxHc6IuzrUPM7msoLneF5lxfJ8ko2/LcFq8EtGlzjkllRpFpp2FtxDviD1lr4mJda4cOuQES4ujH3HP5Shpwa96oqnDENWCL+XPFe+Ur+88tuKTQ2MIX5Iqhs2sMIwsMI1o8HjBi4sMd+kd7qb232XcwWTlP3iIWvq/0D3OxZ6J6uSNyC4UCl781lupLOKrC6ml58RUrYP8nrF0a53+i0hgLuDiCWhj0vkY7W9nJW1no425 andreas@python"
    ];
  };
  nix = {
    channel.enable = false;
    daemonCPUSchedPolicy = "idle";
    registry = {
      nixpkgs.flake = inputs.nixpkgs;
      nix-config.flake = inputs.self;
    };

    package = pkgs.nix;
    settings = {
      auto-optimise-store = true;
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      connect-timeout = 5;
      download-buffer-size = 2147483648; # 2GB
      fallback = true;
      min-free = 1 * GiB;
      max-free = 10 * GiB;
      substituters = [
        "https://nix-community.cachix.org"
        "https://cache.nixos.org"
      ];
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      ];
      trusted-users = [
        "root"
        "@wheel"
      ];
      warn-dirty = false;
    };
    # enable garbage collection; the desktop profile overrides the schedule
    gc = {
      automatic = true;
      dates = lib.mkDefault "weekly";
      persistent = lib.mkDefault true;
      options = "--delete-older-than 30d";
    };
  };

  security.sudo = {
    wheelNeedsPassword = false;
  };

  system.activationScripts.diff = {
    supportsDryActivation = true;
    text = ''
      if [[ -e /run/current-system ]]; then
         ${pkgs.nix}/bin/nix --store daemon store diff-closures /run/current-system "$systemConfig"
      fi
    '';
  };

  home-manager.useGlobalPkgs = true;
  home-manager.useUserPackages = true;
  home-manager.extraSpecialArgs = {
    inherit inputs system;
  };
  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "24.11";
}
