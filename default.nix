{ inputs, config, lib, pkgs, nixpkgs-unstable, ... }:

with lib;
with lib.my;
with inputs; {
  imports =
    [
      home-manager.nixosModules.home-manager
      determinate.nixosModules.default
    ]
    ++ (mapModulesRec' (toString ./modules) import);

  # Common config for all nixos machines to ensure the flake operates soundly
  environment.variables = {
    DOTFILES = dotFilesDir;
    NIXPKGS_ALLOW_UNFREE = "1";
  };

  # Determinate Nix: the determinate module supplies nix.package (Determinate
  # Nix) and runs the daemon through determinate-nixd. Settings below are
  # written to /etc/nix/nix.custom.conf, which Determinate's nix.conf includes.
  nix = {
    settings.experimental-features = [ "nix-command" "flakes" ];

    nixPath = (mapAttrsToList (n: v: "${n}=${v}") inputs) ++ [
      "nixpkgs-overlays=${dotFilesDir}/overlays"
      "dotfiles=${dotFilesDir}"
    ];

    settings.substituters = [
      "https://cache.nixos.org/"
      "https://nix-community.cachix.org"
      "https://ryoppippi.cachix.org"
    ];

    settings.trusted-public-keys = [
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
      "ryoppippi.cachix.org-1:b2LbtWNvJeL/qb1B6TYOMK+apaCps4SCbzlPRfSQIms="
    ];

    # TODO: I had conflicting values here,
    # so had to update. Makes sense -- but what do each of these do?
    registry = {
      nixos.flake = nixpkgs;
      nixpkgs.flake = nixpkgs; # nixpkgs-unstable;
    };

    settings.sandbox = true;

    # Keep the store from filling the disk.  systemd-boot keeps the newest
    # configurationLimit generations bootable; older system generations and
    # unreachable paths are collected weekly.  direnv's preventGC roots survive.
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 30d";
      randomizedDelaySec = "1h";
    };
    optimise.automatic = true;
  };
  system.configurationRevision = mkIf (self ? rev) self.rev;
  system.stateVersion = "20.09";

  # allow users to store fonts easily
  fonts.fontDir.enable = true;

  # Gawk 5.4.1 ships maintainer notes without an Info directory entry.
  # Repair the profile copy before documentation.nix runs install-info.
  environment.extraSetup = mkBefore ''
    notes="$out/share/info/gawknotes.info"
    if [ -f "$notes" ] && ! grep -q START-INFO-DIR-ENTRY "$notes"; then
      cat ${pkgs.writeText "gawknotes-dir-entry" ''
        INFO-DIR-SECTION Software development
        START-INFO-DIR-ENTRY
        * Gawk Maintainer Notes: (gawknotes). Maintaining GNU Awk.
        END-INFO-DIR-ENTRY

      ''} "$notes" > "$notes.tmp"
      mv "$notes.tmp" "$notes"
    fi
  '';

  ## Some reasonable, global defaults
  # This is here to appease 'nix flake check' for generic hosts with no
  # hardware-configuration.nix or fileSystem config.
  fileSystems."/".device = mkDefault "/dev/disk/by-label/nixos";

  boot.loader = {
    efi.canTouchEfiVariables = true;
    systemd-boot.configurationLimit = 10;
    systemd-boot.enable = mkDefault true;
  };

  # bare essentials
  environment.systemPackages = with pkgs; [
    # Expose every executable maintained in this repository's bin/ directory
    # through /run/current-system/sw/bin, independently of the login shell.
    (runCommandLocal "dotfiles-bin" { } ''
      mkdir -p "$out"
      ln -s ${./bin} "$out/bin"
    '')
    coreutils
    wget
    unzip
  ];
}
