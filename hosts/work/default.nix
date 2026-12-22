# Framework laptop (11th-gen Intel), run as an always-on home server that
# also keeps a Sway desktop (currently off).  The roles live in separate files:
#   server.nix   power, Tailscale, remote access, firewall, hosted services
#   desktop.nix  greetd/Sway session, display, audio, media
{ config, pkgs, inputs, lib, ... }:

{
  imports = [
    ./hardware-configuration.nix
    ./disko.nix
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
    # Improvin's dev server (naboo) binds to `dev.local`.  Keep it on
    # loopback: the laptop reaches it through an SSH port forward over the
    # tailnet, never by an open port.
    hosts."127.0.0.1" = [ "dev.local" ];
  };

  # Each Improvin platform has its own dev host, e.g. berte.dev.local, and
  # /etc/hosts can't hold a wildcard.  A local dnsmasq answers dev.local and
  # every name under it with loopback, so new platforms need no list.  It has
  # no upstream of its own: openresolv hands it the upstream servers, which is
  # Tailscale's MagicDNS, so tailnet names keep resolving.
  services.dnsmasq = {
    enable = true;
    settings = {
      interface = "lo";
      bind-interfaces = true;
      listen-address = "127.0.0.1";
      address = "/dev.local/127.0.0.1";
    };
  };
  # Wi-Fi joins the same network as Ethernet, so it is no fallback; Bluetooth
  # is unused.  Leave both radios without drivers.
  boot.blacklistedKernelModules = [ "iwlwifi" "iwlmvm" "btusb" ];

  # Dev servers and editors watch many files; formerly a hand-written
  # /etc/sysctl.conf.
  boot.kernel.sysctl."fs.inotify.max_user_watches" = 524288;

  user.packages = with pkgs; [
    ripgrep
    fzf
    nil
    # Cloudflare Workers deployment and local-development tooling.  nixpkgs'
    # wrangler ships its whole pnpm workspace (about 2 GB); fetch the published
    # CLI through bunx instead, pinned so every run uses the same release.  A project's own node_modules copy wins.
    (writeShellScriptBin "wrangler" ''
      export PATH=${lib.makeBinPath [ nodejs-slim ]}:"$PATH"
      exec ${bun}/bin/bunx wrangler@4.176.0 "$@"
    '')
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
      # Local development database for Improvin, shared with the laptop over
      # the tailnet (never the open internet).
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
