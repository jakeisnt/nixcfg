{ options, config, lib, pkgs, ... }:

with lib;
with lib.my;
let cfg = config.modules.services.calibre;
in {
  options.modules.services.calibre = {
    enable = mkBoolOpt false;
    # Serve the library only on these interfaces; see interfaces.nix.
    interfaces = mkOpt (types.listOf types.str) config.modules.services.interfaces;
  };

  config = mkIf cfg.enable {
    services.calibre-server.enable = true;

    networking.firewall.interfaces = genAttrs cfg.interfaces
      (_: { allowedTCPPorts = [ config.services.calibre-server.port ]; });
  };
}
