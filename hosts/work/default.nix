# Framework laptop (11th-gen Intel), run as an always-on home server that
# also keeps a Sway desktop (currently off).  The roles live in separate files:
#   server.nix   power, Tailscale, remote access, firewall, hosted services
#   desktop.nix  greetd/Sway session, display, audio, media
{ config, pkgs, inputs, lib, ... }:

{
  imports = [
    ./hardware-configuration.nix
    ../personal.nix
    ./server.nix
    ./desktop.nix
  ];

  networking.hostName = "work";
  time.timeZone = "Europe/Stockholm";

  boot.loader = {
    systemd-boot.enable = true;
    efi.canTouchEfiVariables = true;
  };
  # Keep the ESP, and systemd-boot's random seed on it, private to root.
  fileSystems."/boot".options = [ "fmask=0077" "dmask=0077" ];

  networking = {
    useDHCP = false;
    # NetworkManager owns DHCP, Ethernet and Wi-Fi on this host.
    dhcpcd.enable = false;
    networkmanager = {
      enable = true;
    };
  };
  # Wi-Fi joins the same network as Ethernet, so it is no fallback; Bluetooth
  # is unused.  Leave both radios without drivers.
  boot.blacklistedKernelModules = [ "iwlwifi" "iwlmvm" "btusb" ];

  user.packages = with pkgs; [
    ripgrep
    fzf
    nil
    # Cloudflare Workers deployment and local-development tooling.  nixpkgs'
    # wrangler ships its whole pnpm workspace (about 2 GB); fetch the published
    # CLI through bunx instead.  A project's own node_modules copy wins.
    (writeShellScriptBin "wrangler" ''
      export PATH=${lib.makeBinPath [ nodejs-slim ]}:"$PATH"
      exec ${bun}/bin/bunx wrangler@4 "$@"
    '')
  ];

  # Lowercase XDG user directories (~/downloads, not ~/Downloads).  The file
  # ~/.config/user-dirs.dirs is what browsers and portals read; the session
  # variables override the shared ones in modules/xdg.nix to match it.
  home-manager.users.${config.user.name}.xdg.userDirs = let
    home = config.users.users.${config.user.name}.home;
  in {
    enable = true;
    setSessionVariables = false;
    desktop = "${home}/desktop";
    documents = "${home}/documents";
    download = "${home}/downloads";
    music = "${home}/music";
    pictures = "${home}/pictures";
    projects = "${home}/projects";
    publicShare = "${home}/public";
    templates = "${home}/templates";
    videos = "${home}/videos";
  };
  environment.sessionVariables = lib.mapAttrs (_: lib.mkForce) {
    XDG_DESKTOP_DIR = "$HOME/desktop";
    XDG_DOWNLOAD_DIR = "$HOME/downloads";
    XDG_DOWNLOADS_DIR = "$HOME/downloads";
    XDG_PICTURES_DIR = "$HOME/pictures";
    XDG_MUSIC_DIR = "$HOME/music";
  };
  # Create only the downloads folder; the rest appear when something uses them.
  systemd.tmpfiles.rules = [
    "d ${config.users.users.${config.user.name}.home}/downloads 0755 ${config.user.name} users -"
  ];

  # Run prebuilt binaries from npm, such as wrangler's workerd, unpatched.
  programs.nix-ld.enable = true;

  programs.ssh.startAgent = true;

  modules = {
    editors = {
      default = "nvim";
      vim.enable = true;
      emacs.enable = false;
    };
    dev = {
      ai.enable = true;
      python.enable = true;
      # Local development database for Improvin.
      postgresql.enable = true;
      docker = {
        enable = true;
        podman = true;
      };
    };
    shell = {
      git.enable = true;
      onepassword.enable = true;
      file.enable = true;
      nushell.enable = true;
      gnupg = {
        enable = true;
        gui = true;
        cacheTTL = 60480000;
      };
      direnv = {
        enable = true;
        preventGC = true;
      };
    };
  };
}
