{
  dataRoot,
  hostname,
}:
{
  config,
  inputs,
  lib,
  ...
}:
{
  _file = ./default.nix;
  services.syncthing = {
    enable = true;
    settings = import "${inputs.self}/modules/services/syncthing/settings.nix" {
      azHosts = config.az-hosts;
      homeDirectory = config.home.homeDirectory;
      inherit dataRoot hostname lib;
    };
  };
}
