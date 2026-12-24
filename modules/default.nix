{ inputs, ... }:
{
  imports = [
    inputs.agenix.nixosModules.age
    inputs.home-manager.nixosModules.home-manager
    ./misc/common
    ./misc/hosts
    ./misc/username
    ./services/storage-box/options.nix
  ];
}
