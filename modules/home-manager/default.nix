{ inputs, ... }:
{
  imports = [
    inputs.agenix.homeManagerModules.default
    "${inputs.self}/modules/misc/hosts"
    "${inputs.self}/modules/misc/username"
    ./common
  ];
}
