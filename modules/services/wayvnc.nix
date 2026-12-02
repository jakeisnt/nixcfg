{ config, lib, pkgs, ... }:

# Share the running Sway desktop over VNC on the Tailscale address.
#
# WARNING: without a wayvnc config enabling auth, anyone who can reach port
# 5900 on the tailnet controls the logged-in session.  Keep this off unless
# tailnet ACLs restrict the port, or add enable_auth/TLS first.

with lib;
with lib.my;
let
  cfg = config.modules.services.wayvnc;
  tailscale = config.services.tailscale;
in {
  options.modules.services.wayvnc = {
    enable = mkBoolOpt false;
    port = mkOpt types.port 5900;
  };

  config = mkIf cfg.enable {
    assertions = [
      { assertion = tailscale.enable; message = "modules.services.wayvnc listens on the Tailscale address"; }
      { assertion = config.modules.desktop.sway.enable; message = "modules.services.wayvnc shares a Sway session"; }
    ];

    networking.firewall.interfaces.${tailscale.interfaceName}.allowedTCPPorts = [ cfg.port ];

    # Start once per Sway session; Sway may start before Tailscale has an address.
    home.configFile."sway/config".text = mkAfter ''

      exec ${pkgs.writeShellScript "wayvnc-tailscale" ''
        until address=$(${tailscale.package}/bin/tailscale ip -4 2>/dev/null) && [ -n "$address" ]; do
          ${pkgs.coreutils}/bin/sleep 2
        done
        exec ${pkgs.wayvnc}/bin/wayvnc "$address" ${toString cfg.port}
      ''}
    '';
  };
}
