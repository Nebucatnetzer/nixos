# https://github.com/direnv/direnv/issues/1653
final: prev: {
  direnv = prev.direnv.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./direnv-ctrl-c-reload-loop.patch ];
  });
}
