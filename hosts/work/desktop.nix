# The Framework's local Sway desktop, display and media.
#
# Sway and AirPlay mirroring are currently off: this is a terminal-only server.
# Set both `enable`s at the bottom to bring the desktop back.
{ config, pkgs, lib, ... }:

let
  sway = config.modules.desktop.sway;
in
{
  # greetd owns the graphical session; keep shell logins as ordinary shells.
  modules.shell.loginInit = lib.mkForce "";
  home.configFile."nushell/login.nu" = lib.mkForce { text = ""; };

  # Keep a GUI available for the AirPlay receiver without disturbing tty1.
  services.greetd = lib.mkIf sway.enable {
    enable = true;
    useTextGreeter = true;
    settings = {
      terminal.vt = lib.mkForce 2;
      initial_session = {
        command = "/run/current-system/sw/bin/sway";
        user = "jake";
      };
      default_session = {
        command = "${pkgs.greetd}/bin/agreety --cmd /run/current-system/sw/bin/sway";
        user = "greeter";
      };
    };
  };
  systemd.services.greetd = lib.mkIf sway.enable {
    unitConfig.Conflicts = lib.mkForce [ "getty@tty2.service" ];
    serviceConfig.TTYPath = lib.mkForce "/dev/tty2";
  };
  systemd.services."autovt@tty2" = lib.mkIf sway.enable { enable = false; };

  # Without the desktop theme's fonts, headless Chrome still needs Latin,
  # symbol and emoji coverage to render pages and screenshots faithfully.
  fonts.enableDefaultPackages = true;

  services.libinput.enable = true;
  # Automount storage devices, only for a local desktop session.
  services.devmon.enable = sway.enable;
  security.rtkit.enable = config.modules.hardware.audio.enable;

  user.extraGroups = [
    # unprivileged access to storage devices
    "storage"
    # for scanner
    "scanner"
    # backlight control, see below
    "video"
  ];

  user.packages = with pkgs; [
    (writeShellScriptBin "brightness" ''
      export PATH=${lib.makeBinPath [ brightnessctl ]}:"$PATH"
      exec ${bun}/bin/bun ${../../bin/brightness.ts} "$@"
    '')
  ];

  # Permit backlight control from SSH, without an active graphical session.
  services.udev.extraRules = ''
    ACTION=="add", SUBSYSTEM=="backlight", RUN+="${pkgs.coreutils}/bin/chgrp video /sys%p/brightness", RUN+="${pkgs.coreutils}/bin/chmod g+w /sys%p/brightness"
  '';
  # Override systemd's restored brightness with a usable level when starting the server.
  systemd.services.server-backlight-off = {
    description = "Start the server with a usable display backlight level";
    wantedBy = [ "multi-user.target" ];
    after = [ "systemd-backlight@backlight:intel_backlight.service" ];
    serviceConfig = {
      Type = "oneshot";
      ExecStart = "${pkgs.brightnessctl}/bin/brightnessctl --device=intel_backlight --min-value=0 set 10%";
    };
  };

  modules = {
    desktop.sway = {
      enable = false;
      fancy = true;
      scale = 1.0;
    };
    # Chrome also serves headless browser automation (Puppeteer).
    browsers = {
      default = "chrome";
      chrome.enable = true;
    };
    # Off until it is wanted for audio experiments; AirPlay needs it.
    hardware.audio.enable = false;
    services = {
      # Stream audio to AirPlay speakers, such as the Belkin receiver.
      airplay.sender.enable = false;
      # Receive iPhone screen mirroring; needs Sway.
      airplay.mirroring.enable = false;
      # Desktop sharing over Tailscale; unauthenticated, so off (see module).
      wayvnc.enable = false;
    };
  };
}
