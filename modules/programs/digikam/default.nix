{ config, pkgs, ... }:
{
  environment.systemPackages = [
    pkgs.digikam
    pkgs.tesseract # OCR in digiKam
  ];

  home-manager.users.${config.az-username} =
    { config, ... }:
    {
      home = {
        file.".config/digikamrc".source =
          config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.nixos/modules/programs/digikam/config/digikamrc";
        file.".config/digikam_systemrc".source =
          config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.nixos/modules/programs/digikam/config/digikam_systemrc";
      };
    };
}
