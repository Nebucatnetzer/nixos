# TODO: Remove once nixpkgs-unstable ships darktable 5.8.
final: prev: {
  darktable = prev.darktable.overrideAttrs (old: rec {
    version = "5.8.0";
    src = final.fetchurl {
      url = "https://github.com/darktable-org/darktable/releases/download/release-${version}/darktable-${version}.tar.xz";
      hash = "sha256-nZfPPDrfJg79ccx5zqmsBmxtg5XpZ+umTM8goOMnMa8=";
    };
    buildInputs = old.buildInputs ++ [ final.libarchive ];
  });
}
