# The Framework as an always-on home server, reachable over Tailscale.
#
# Hardware notes: no battery is present (only ACAD under power_supply), so
# there is no charge limit to manage.  Prefer the Ethernet expansion card over
# Wi-Fi; NetworkManager picks it up automatically.
{ config, pkgs, lib, ... }:

let
  tailscale = config.services.tailscale;
in
{
  ## Power: stay up with the lid closed and never sleep.
  services.logind.settings.Login = {
    HandleLidSwitch = "ignore";
    HandleLidSwitchExternalPower = "ignore";
    HandleLidSwitchDocked = "ignore";
    HandleSuspendKey = "ignore";
    HandleHibernateKey = "ignore";
    IdleAction = "ignore";
  };
  systemd.sleep.settings.Sleep = {
    AllowSuspend = false;
    AllowHibernation = false;
    AllowHybridSleep = false;
    AllowSuspendThenHibernate = false;
  };
  # Keep the session reachable over SSH/Tailscale while idle.
  modules.wayland.swaylock.idle.enable = false;

  ## Kernel and hardware upkeep.
  # The LTS kernel: fewer regressions for a machine nobody is watching.
  boot.kernelPackages = pkgs.linuxPackages;
  # intel_pstate's "powersave" still boosts on demand; "performance" only
  # keeps a closed, always-on laptop hot.
  powerManagement.cpuFreqGovernor = "powersave";
  # Firmware updates (fwupdmgr) and EC inspection (framework_tool).
  services.fwupd.enable = true;
  environment.systemPackages = [ pkgs.framework-tool ];
  # Warn logged-in users when the NVMe reports trouble.
  services.smartd = {
    enable = true;
    notifications.wall.enable = true;
  };
  # Bound the journal; the root disk is shared with the Nix store.
  services.journald.extraConfig = ''
    SystemMaxUse=1G
  '';

  ## Tailscale.
  services.tailscale = {
    enable = true;
    package = pkgs.unstable.tailscale;
    openFirewall = true;
    # Authenticate tailnet SSH connections using Tailscale identities.
    extraSetFlags = [ "--ssh" ];
  };
  # The clock can reset on boot, making Tailscale's TLS login fail.
  # Wait for NTP before reconnecting with the saved Tailscale identity.
  services.timesyncd.enable = true;
  # The kernel sets the system clock from the RTC when this driver loads.  Load
  # it in the initrd, so that happens before systemd restores timesyncd's saved
  # time; loaded later, a reset RTC would turn the clock back to 2021.
  boot.initrd.kernelModules = [ "rtc_cmos" ];
  systemd.additionalUpstreamSystemUnits = [ "systemd-time-wait-sync.service" ];
  systemd.services.systemd-time-wait-sync.wantedBy = [ "time-sync.target" ];
  systemd.services.tailscaled = {
    wants = [ "network-online.target" "time-sync.target" ];
    after = [ "network-online.target" "time-sync.target" ];
  };
  # Bring the saved login online even if Tailscale was previously stopped.
  # Run as root at boot and whenever the daemon restarts, without a desktop
  # login.  Named apart from nixpkgs' authKeyFile-driven tailscaled-autoconnect.
  systemd.services.tailscale-reconnect = {
    description = "Connect Tailscale using the saved login";
    wantedBy = [ "multi-user.target" "tailscaled.service" ];
    wants = [ "tailscaled.service" ];
    after = [ "tailscaled.service" ];
    partOf = [ "tailscaled.service" ];
    startLimitIntervalSec = 0;
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      # No preference flags: preserve the existing login and network settings.
      ExecStart = "${lib.getExe tailscale.package} up";
      TimeoutStartSec = "30s";
      Restart = "on-failure";
      RestartSec = "10s";
    };
  };

  ## Remote access, on the tailnet only.
  # Hosted services (Home Assistant, ...) open their ports here.
  modules.services.interfaces = [ tailscale.interfaceName ];
  modules.services.ssh.enable = true;
  services.openssh = {
    startWhenNeeded = false;
    openFirewall = false;
  };
  # Mosh starts through SSH, then uses UDP for the terminal session.
  programs.mosh = {
    enable = true;
    openFirewall = false;
  };
  networking.firewall.interfaces.${tailscale.interfaceName} = {
    allowedTCPPorts = [ 22 ];
    allowedUDPPortRanges = [ { from = 60000; to = 61000; } ];
  };

  ## Hosted services.
  modules.services.flake-update.enable = true;
  # Terminal sessions, reached with `rex -S ssh://jake@work`.
  modules.services.rex.enable = true;
  # Home automation with Matter sensors; the UI is reachable over Tailscale.
  modules.services.home-assistant.enable = true;
}
