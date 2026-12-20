# flake.nix --- the heart of my dotfiles #
# Author:  Henrik Lissner <henrik@lissner.net> ++ Jake Chvatal <jakechvatal@gmail.com>
# URL:     https://github.com/jakeisnt/nixcfg
# License: MIT

{
  description = "jakeisnt's nix configuration";

  inputs = {
    # Two inputs so I can track them separately at different rates.
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";

    # Determinate Nix: Determinate Systems' Nix distribution plus determinate-nixd.
    # Do not make this follow nixpkgs; it must use its own pinned, cached Nix.
    determinate = {
      url = "https://flakehub.com/f/DeterminateSystems/determinate/3";
    };

    nix-darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager/release-26.05";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Declarative disk partitioning, used at install time.
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # pm, the project manager CLI (`p`).
    pm = {
      url = "github:jakeisnt/pm";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Rex, the terminal multiplexer (prebuilt stable channel).
    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/stable.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = inputs@{ self, nixpkgs, nixpkgs-unstable, ... }:
    let
      inherit (lib) attrValues;
      inherit (lib.my) mapModules mapModulesRec mapHosts mapDarwinHosts;

      system = "x86_64-linux";
      darwinSystem = "aarch64-darwin";

      mkPkgs = pkgs: extraOverlays:
        import pkgs {
          inherit system;
          config = {
            android_sdk.accept_license = true;
            allowUnfree = true;
          };
          overlays = [ self.overlays.default ] ++ extraOverlays
            ++ (attrValues (builtins.removeAttrs self.overlays [ "default" ]));
        };

      uPkgs = mkPkgs nixpkgs-unstable [ ];

      pkgs = mkPkgs nixpkgs [
        (self: super: {
          unstable = uPkgs;
        })
      ];


      lib = nixpkgs.lib.extend (
        self: super: {
          my =
            import ./lib.nix {
              inherit pkgs inputs;
              lib = self;
            };
        }
      );
    in
      {
      overlays = (mapModules ./overlays import) // {
        default = final: prev: {
          unstable = uPkgs;
          my = self.packages."${system}";
        };
      };

      packages."${system}" = mapModules ./packages (p: pkgs.callPackage p {});

      nixosModules = {
        dotfiles = import ./.;
      } // mapModulesRec ./modules import;

      nixosConfigurations = mapHosts ./hosts { inherit system; };

      darwinConfigurations = mapDarwinHosts ./hosts/darwin { system = darwinSystem; };

      checks = {
        "${system}" = {
          work = self.nixosConfigurations.work.config.system.build.toplevel;
          xps = self.nixosConfigurations.xps.config.system.build.toplevel;
        };
        "${darwinSystem}" = {
          mac = self.darwinConfigurations.mac.system;
        };
      };

      devShells = {
        "${system}".default = pkgs.mkShell {
          name = "nixos-config";
          packages = [ pkgs.bun ];
        };
        "aarch64-darwin".default = let
          darwinPkgs = import nixpkgs { system = "aarch64-darwin"; };
        in darwinPkgs.mkShell {
          name = "nixos-config";
          packages = [ darwinPkgs.bun ];
        };
      };

      apps."${system}".default = {
        type = "app";
        program = "${./bin/hey.ts}";
      };
    };
}
