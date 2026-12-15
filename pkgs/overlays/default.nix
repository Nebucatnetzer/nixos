[
  # TODO: Remove once the nixos-26.05 channel ships nginx >= 1.30.7.
  # Fixes CVE-2026-123007, CVE-2026-123633, CVE-2026-121810, CVE-2026-118899 and others.
  (final: prev: {
    nginxStable = prev.nginxStable.overrideAttrs (old: {
      version = "1.30.7";
      src = final.fetchurl {
        url = "https://nginx.org/download/nginx-1.30.7.tar.gz";
        hash = "sha256-JWW1yDcFDpWPcPsPc8SOK8pFQq00n9NW9G+wxyYQvG4=";
      };
    });
  })
  # TODO: Remove once nixpkgs fixes the syncthingtray tests for Qt 6.12.
  # Qt 6.12 drops the password from the URL in network error messages, so the
  # connector test waits for "nobody:supersecret@" forever and the build fails.
  # The replace fails on purpose if upstream changes the line, so this gets noticed.
  (final: prev: {
    syncthingtray = prev.syncthingtray.overrideAttrs (old: {
      postPatch = (old.postPatch or "") + ''
        substituteInPlace syncthingconnector/tests/connectiontests.cpp \
          --replace-fail '"nobody:supersecret@"' '"nobody@"'
      '';
    });
  })
  (import ./nix-direnv.nix)
  (import ./direnv.nix)
]
