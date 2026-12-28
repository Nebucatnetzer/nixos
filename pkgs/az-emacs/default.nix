{
  pkgs,
  unstable-pkgs,
  lib,
  emacsDir,
  emacsPackagesFor,
  emacs-nox,
  writeShellApplication,
  runCommand,
}:
let
  emacsConfig = runCommand "az-emacs-config" { } ''
    cp -r ${emacsDir}/emacs.d $out
    chmod -R u+w $out
    # Bundle a terminal-only feature-flag file so the nox build does not pick
    # up the GUI variables.el from ~/.emacs.d (which would enable scroll bars,
    # pdf-tools, fonts, ... that don't exist in a no-X Emacs).
    cp ${./nox-variables.el} $out/variables.el
    substituteInPlace $out/init.el \
      --replace-fail '~/.nixos/modules/home-manager/programs/emacs/emacs.d/lib/' '${placeholder "out"}/lib/' \
      --replace-fail '~/.nixos/modules/home-manager/programs/emacs/emacs.d/modules.el' '${placeholder "out"}/modules.el' \
      --replace-fail '~/.emacs.d/variables.el' '${placeholder "out"}/variables.el'
  '';

  emacsPkgSet = (emacsPackagesFor emacs-nox).overrideScope (
    lib.composeExtensions (import (emacsDir + "/package-overrides.nix") { inherit pkgs; }) (
      # Skip ahead-of-time native compilation; Emacs JIT-compiles the packages at runtime.
      _: _: {
        emacs = emacs-nox // {
          withNativeCompilation = false;
        };
      }
    )
  );

  emacsWithPkgs = emacsPkgSet.emacsWithPackages (
    epkgs:
    import (emacsDir + "/extra-packages.nix") {
      inherit
        pkgs
        unstable-pkgs
        epkgs
        lib
        ;
      includeGuiPackages = false;
      includeExtendedPackages = false;
    }
  );
in
writeShellApplication {
  name = "az-emacs";
  runtimeInputs = [
    emacsWithPkgs
  ]
  ++ import (emacsDir + "/runtime-tools.nix") {
    inherit pkgs unstable-pkgs lib;
    includeLanguageTools = false;
    includeOrgExport = false;
  };
  meta = {
    description = "Andreas's terminal Emacs setup, bundled for portable nix run";
    mainProgram = "az-emacs";
    platforms = lib.platforms.linux;
  };
  text = ''
    exec ${emacsWithPkgs}/bin/emacs --init-directory ${emacsConfig} "$@"
  '';
}
