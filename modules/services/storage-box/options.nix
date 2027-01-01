{ lib, ... }:
{
  options = {
    az-storage-box = lib.mkOption {
      type = lib.types.attrs;
      default = { };
      description = ''
        restic settings for the Hetzner Storage Box: repository, extraResticArgs and
        pruneResticArgs. Set by modules/services/storage-box/hetzner.nix. Every module
        that reads this option imports that file.
      '';
    };
  };
  config = { };
}
