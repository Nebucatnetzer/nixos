{
  config,
  lib,
  pkgs,
  ...
}:
{
  services.fail2ban = {
    enable = true;
    ignoreIP = [
      "10.7.89.0/24"
      "10.70.89.0/24"
    ];
    bantime = "1h";
    bantime-increment = {
      enable = true;
      maxtime = "1w";
    };
    # Month-long bans add up to thousands of IPs. An ipset needs one iptables rule, iptables-allports one per IP.
    banaction-allports = "iptables-ipset-proto6-allports";
    extraPackages = [ pkgs.ipset ];
  };

  # The ipset actions include iptables.conf, so this covers every jail.
  environment.etc."fail2ban/action.d/iptables.local".text = ''
    [Init]
    blocktype = DROP
  '';

  # The NixOS module restarts fail2ban only for its own three files, not for filters or actions.
  systemd.services.fail2ban.restartTriggers = lib.mapAttrsToList (_: file: file.source) (
    lib.filterAttrs (name: _: lib.hasPrefix "fail2ban/" name) config.environment.etc
  );
}
