{
  rulesFile,
}:
{
  config,
  lib,
  pkgs,
  ...
}:
let
  notifierPrivileges = lib.concatStringsSep "\\n" [
    "Devices=listen"
    "Policy=list"
    "Exceptions=listen"
  ];
in
{
  _file = ./default.nix;

  services.usbguard = {
    enable = true;
    rules = builtins.readFile rulesFile;
  };

  systemd.tmpfiles.rules = [
    "f+ /var/lib/usbguard/IPCAccessControl.d/${config.az-username} 0600 root root - ${notifierPrivileges}"
  ];

  systemd.user.services.usbguard-notifier = {
    description = "USBGuard desktop notifications";
    wantedBy = [ "graphical-session.target" ];
    partOf = [ "graphical-session.target" ];
    after = [ "graphical-session.target" ];
    serviceConfig = {
      ExecStart = lib.getExe pkgs.usbguard-notifier;
      Restart = "on-failure";
    };
  };
}
