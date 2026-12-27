# Framework laptop (11th-gen Intel), run as an always-on home server that
# also keeps a Sway desktop (currently off).  The roles live in separate files:
#   server.nix   power, Tailscale, remote access, firewall, hosted services
#   desktop.nix  greetd/Sway session, display, audio, media
{ config, pkgs, inputs, lib, ... }:

let
  # This machine's Tailscale IPv4 address, from `tailscale ip -4`.  Stable
  # unless the node is removed from the tailnet and added again.
  improvinDevIp = "100.99.149.121";
in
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
    # naboo binds to `dev.internal` when it's served to the tailnet (below).
    # Resolve it here too, so naboo starts even before split DNS answers.
    hosts.${improvinDevIp} = [ "dev.internal" ];
  };

  ## Improvin dev servers on the tailnet, e.g. from a phone.
  # Each platform is served at <platform>.dev.internal (naboo on 8080, pumbaa
  # on 8081).  Not .local: iOS only resolves .local through mDNS.  This
  # dnsmasq answers dev.internal and every name under it with this machine's
  # tailnet address, and nothing else; Tailscale split DNS sends dev.internal
  # lookups here, from every tailnet device including this one.  It isn't the
  # system resolver, so it never competes with MagicDNS for resolv.conf.
  services.dnsmasq = {
    enable = true;
    resolveLocalQueries = false;
    settings = {
      interface = config.services.tailscale.interfaceName;
      # tailscale0 can come up after dnsmasq starts.
      bind-dynamic = true;
      # Answer only dev.internal; forward nothing.
      no-resolv = true;
      # Not /etc/hosts' names, which are for this machine alone.
      no-hosts = true;
      local = "/dev.internal/";
      # Log each lookup to the journal, to see which devices ask.
      log-queries = true;
      address = "/dev.internal/${improvinDevIp}";
    };
  };
  networking.firewall.interfaces.${config.services.tailscale.interfaceName} = {
    # 8091 is veruna, the translations server naboo loads its texts from.
    allowedTCPPorts = [ 53 8080 8081 8091 ];
    allowedUDPPorts = [ 53 ];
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
      ios.enable = true;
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
