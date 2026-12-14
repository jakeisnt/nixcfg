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

  networking = {
    useDHCP = false;
    # NetworkManager owns DHCP, Ethernet and Wi-Fi on this host.
    dhcpcd.enable = false;
    networkmanager = {
      enable = true;
      wifi.powersave = false; # no wifi lag
    };
  };

  user.packages = with pkgs; [
    ripgrep
    fzf
    nil
    tmux
    zellij
    # Cloudflare Workers deployment and local-development tooling.
    wrangler
  ];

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
