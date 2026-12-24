{
  config,
  inputs,
  pkgs,
  unstable-pkgs,
  ...
}:
let
  azPkgs = import "${inputs.self}/pkgs" { inherit pkgs unstable-pkgs; };
in
{
  environment.systemPackages = [ azPkgs.darktable-dimmed ];

  home-manager.users.${config.az-username} =
    { config, ... }:
    {
      # darktable rewrites darktablerc on exit. It writes through the symlink.
      home.file.".config/darktable/darktablerc".source =
        config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.nixos/modules/programs/darktable/config/darktablerc";
      # darktable lists soft proof profiles only from color/out.
      home.file.".config/darktable/color/out/SaalDigital_PhotoPrints_matte.icc".source =
        config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/data/98_applications/photo_profiles/saal_digital_icc/SaalDigital_PhotoPrints_matte.icc";
      # darktable runs luarc on every start. Import new files from the workbench.
      home.file.".config/darktable/luarc".text = ''
        local dt = require "darktable"
        dt.database.import(os.getenv("HOME") .. "/data/20_pictures/0_workbench")
      '';
      # Link the entries one by one. darktable downloads packs into spektrafilm/packs.
      xdg.dataFile = {
        "darktable/spektrafilm/pack.json".source = ./spektrafilm/pack.json;
        "darktable/spektrafilm/profiles".source = ./spektrafilm/profiles;
        "darktable/spektrafilm/spectra_lut_athanor2027.f32".source =
          ./spektrafilm/spectra_lut_athanor2027.f32;
      };
    };
}
