{
  description = "Andreas Zweili's Nixos configuration";
  inputs = {
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    fox-flss = {
      url = "github:Nebucatnetzer/fii_linux?ref=flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    meta-search = {
      url = "git+ssh://git@git.zweili.org/Nebucatnetzer/meta-search.git";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixpkgs.url = "https://channels.nixos.org/nixos-26.11/nixexprs.tar.zst";
    nixpkgs-unstable.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";
    # Zotero is broken in unstable
    nixpkgs-zotero.url = "github:NixOS/nixpkgs/363fdbe57ed052c76e816e6270206b0cb348e53a";
    # look here for the hardware options https://github.com/NixOS/nixos-hardware/blob/master/flake.nix#L5
    nixos-hardware.url = "github:nixos/nixos-hardware";
    plasma-manager = {
      url = "github:nix-community/plasma-manager";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.home-manager.follows = "home-manager";
    };
    # This repo holds the agenix files. It must never get a push mirror.
    secrets = {
      url = "git+ssh://git@git.zweili.org/Nebucatnetzer/nixos-age-keys.git";
      flake = false;
    };
  };

  outputs =
    inputs@{
      home-manager,
      nixpkgs,
      nixpkgs-unstable,
      nixpkgs-zotero,
      ...
    }:
    let
      mkComputer = import ./lib/mk_computer.nix;
      hosts = {
        "capricorn" = {
          home-module = "desktop";
        };
        "fenoglio" = {
          home-module = "management";
        };
        "gwyn" = {
          home-module = "headless";
        };
      };
      azPkgs = import ./pkgs { inherit pkgs unstable-pkgs; };
      hostConfigs = nixpkgs.lib.attrsets.mapAttrs (
        hostname:
        {
          home-module ? "headless",
        }:
        (mkComputer {
          inherit
            inputs
            hostname
            home-module
            pkgs
            unstable-pkgs
            ;
        })
      ) hosts;
      pkgs = import nixpkgs {
        system = "x86_64-linux";
        config = {
          allowUnfree = true;
          permittedInsecurePackages = [
            "python3.13-beets-2.5.1"
          ];
        };
        overlays = import ./pkgs/overlays;
      };
      # Python tools for every dev shell. A function of the package set, so the tools
      # use the same interpreter as the libraries of the shell and can import them.
      pythonTools = python: [
        python.black
        python.docformatter
        python.isort
        python.mypy
        python.pylint
        python.python-lsp-ruff
        python.python-lsp-server
        python.ruff
      ];
      unstable-pkgs = import nixpkgs-unstable {
        system = "x86_64-linux";
        config.allowUnfree = true;
        overlays = [
          # Zotero comes from the pinned commit, with the dependencies it was built
          # against there.
          (final: prev: { inherit (zotero-pkgs) zotero; })
          (import ./pkgs/overlays/darktable.nix)
        ];
      };
      zotero-pkgs = import nixpkgs-zotero {
        system = "x86_64-linux";
        config.allowUnfree = true;
      };
    in
    {
      nixosConfigurations = hostConfigs;
      devShells."x86_64-linux" = {
        default = pkgs.callPackage ./shell.nix { inherit pkgs pythonTools unstable-pkgs; };
        # Tests and type checks for the FastAPI services in pkgs/, for example link-inbox.
        fastapi = pkgs.mkShellNoCC {
          packages = [
            (pkgs.python3.withPackages (
              python:
              pythonTools python
              ++ [
                python.fastapi
                python.httpx
                python.pytest
                python.uvicorn
              ]
            ))
          ];
        };
      };
      # Package sets, not derivations, so they cannot live in packages.
      legacyPackages."x86_64-linux" = {
        inherit azPkgs pkgs unstable-pkgs;
      };
      packages."x86_64-linux" = {
        inherit (azPkgs) az-emacs;
        # Builds the toplevel of every host, for example to test an update.
        all-hosts = pkgs.linkFarm "all-hosts" (
          nixpkgs.lib.mapAttrs (hostname: host: host.config.system.build.toplevel) hostConfigs
        );
      };
      homeConfigurations = {
        "zweili@CO-NB-102" = home-manager.lib.homeManagerConfiguration {
          inherit pkgs;
          modules = [
            ./modules/home-manager/profiles/work-wsl.nix
            {
              az-hosts = import "${inputs.self}/modules/misc/hosts/hosts.nix";
              az-username = "zweili";
            }
          ];
          extraSpecialArgs = {
            inherit inputs unstable-pkgs;
          };
        };
      };
    };
}
