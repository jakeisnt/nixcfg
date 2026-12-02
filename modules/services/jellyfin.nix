# Finally, a decent open alternative to Plex!

{ options, config, lib, pkgs, ... }:

with lib;
with lib.my;
let cfg = config.modules.services.jellyfin;
in {
  options.modules.services.jellyfin = {
    enable = mkBoolOpt false;
    # Serve the web UI only on these interfaces; see interfaces.nix.
    interfaces = mkOpt (types.listOf types.str) config.modules.services.interfaces;
  };

  config = mkIf cfg.enable {
    services.jellyfin.enable = true;

    # 8096 is HTTP only.  LAN client discovery (UDP 7359) and DLNA are left
    # closed; clients connect by address.
    networking.firewall.interfaces = genAttrs cfg.interfaces
      (_: { allowedTCPPorts = [ 8096 ]; });

    user.extraGroups = [ "jellyfin" ];
  };
}
