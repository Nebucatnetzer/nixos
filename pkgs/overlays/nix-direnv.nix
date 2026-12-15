final: prev: {
  nix-direnv = prev.nix-direnv.overrideAttrs (old: {
    src = old.src.overrideAttrs (unresholved: {
      patches = (unresholved.patches or [ ]) ++ [ ./nix-direnv-refresh-only-symlinks.patch ];
    });
  });
}
