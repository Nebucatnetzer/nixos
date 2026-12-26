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
    let
      darktableDirectory = "data/98_applications/darktable";
    in
    {
      # home-manager cannot place files inside this link, so they target darktableDirectory.
      xdg.configFile."darktable".source =
        config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/${darktableDirectory}";
      # darktable rewrites darktablerc on exit. It writes through the symlink.
      home.file."${darktableDirectory}/darktablerc".source =
        config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.nixos/modules/programs/darktable/config/darktablerc";
      # darktable lists soft proof profiles only from color/out.
      home.file."${darktableDirectory}/color/out/SaalDigital_PhotoPrints_matte.icc".source =
        config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/data/98_applications/photo_profiles/saal_digital_icc/SaalDigital_PhotoPrints_matte.icc";
      # darktable runs luarc on every start.
      # Import only the original folders, so the exports stay out of the library.
      home.file."${darktableDirectory}/luarc".text = ''
        local dt = require "darktable"
        local workbench = os.getenv("HOME") .. "/data/20_pictures/0_workbench"
        local fd_command = "${pkgs.fd}/bin/fd --type directory --exact-depth 2"
          .. " --glob original --format '{}' '" .. workbench .. "'"
        local listing = io.popen(fd_command)
        for directory in listing:lines() do
          dt.database.import(directory)
        end
        listing:close()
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
