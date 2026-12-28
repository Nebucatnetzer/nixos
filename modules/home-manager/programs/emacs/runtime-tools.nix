{
  pkgs,
  unstable-pkgs,
  lib,
  # Language servers, formatters and linters that Emacs shells out to per
  # language. Disabled for the portable terminal az-emacs build, which ships
  # only the language-agnostic tooling the config uses everywhere.
  includeLanguageTools ? true,
  # pandoc for org export. az-emacs only reads and writes org files.
  includeOrgExport ? true,
}:
[
  pkgs.direnv # envrc-global-mode shells out to this for per-project tooling
  pkgs.emacs-lsp-booster # eglot-booster shells out to this
  pkgs.fd
  pkgs.hurl # required for hurl-mode
  pkgs.nixfmt # format-all runs this on every .nix save
  pkgs.ripgrep
  pkgs.shellcheck # shell script linter
  pkgs.shfmt # formatting bash scripts
]
++ lib.optionals includeLanguageTools [
  pkgs.deadnix
  pkgs.multimarkdown
  pkgs.nixd # Nix language server
  unstable-pkgs.prettier # formatting files
  pkgs.statix
]
++ lib.optionals includeOrgExport [
  pkgs.pandoc
]
