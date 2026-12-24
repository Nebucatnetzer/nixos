{
  home-module,
  hostname,
  inputs,
  pkgs,
  unstable-pkgs,
  username ? "andreas",
}:
inputs.nixpkgs.lib.nixosSystem {
  inherit pkgs;
  specialArgs = {
    inherit inputs unstable-pkgs;
  };
  modules = [
    # System configuration for this host
    "${inputs.self}/systems/${hostname}"
    # Common configuration
    "${inputs.self}/modules"
    (
      { config, ... }:
      {
        az-hosts = import "${inputs.self}/modules/misc/hosts/hosts.nix";
        az-username = username;
        networking.hostName = hostname;
        home-manager.backupFileExtension = "hmbpk";
        home-manager.extraSpecialArgs = {
          inherit inputs unstable-pkgs;
        };
        home-manager.sharedModules = [
          { inherit (config) az-hosts az-username; }
        ];
        home-manager.users.${username}.imports = [
          "${inputs.self}/modules/home-manager/profiles/${home-module}.nix"
        ];
      }
    )
  ];
}
