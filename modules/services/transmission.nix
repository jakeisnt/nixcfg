{ config, options, pkgs, lib, my, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.services.transmission;
  rpcPort = config.services.transmission.settings.rpc-port;
  peerPort = config.services.transmission.settings.peer-port;
in {
  options.modules.services.transmission = {
    enable = mkBoolOpt false;
    # Serve the RPC/web UI only on these interfaces; see interfaces.nix.
    interfaces = mkOpt (types.listOf types.str) config.modules.services.interfaces;
  };

  config = mkIf cfg.enable {
    services.transmission = {
      enable = true;
      home = "${homeDir}/torrents";
      settings = {
        incomplete-dir-enabled = true;
        # RPC stays on localhost unless a host exposes it.  The firewall then
        # limits the interfaces; the whitelist limits sources (100.* covers
        # Tailscale's CGNAT range).
        rpc-bind-address = if cfg.interfaces == [ ] then "127.0.0.1" else "0.0.0.0";
        rpc-whitelist = "127.0.0.1,192.168.*.*,100.*.*.*";
        rpc-host-whitelist = "*";
        rpc-host-whitelist-enabled = true;
        ratio-limit = 0;
        ratio-limit-enabled = true;
      };
    };

    networking.firewall = {
      # BitTorrent peers must reach us from anywhere.
      allowedTCPPorts = [ peerPort ];
      allowedUDPPorts = [ peerPort ];
      interfaces = genAttrs cfg.interfaces (_: { allowedTCPPorts = [ rpcPort ]; });
    };

    user.extraGroups = [ "transmission" ];
  };
}
