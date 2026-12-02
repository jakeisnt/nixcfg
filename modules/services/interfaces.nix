{ config, lib, ... }:

# One firewall convention for self-hosted services.
#
# Web UIs and APIs (Home Assistant, Jellyfin, Calibre, Transmission RPC, ...)
# open their ports only on the interfaces listed here, never globally.  Each
# service module has its own `interfaces` option that defaults to this list,
# so a host decides once where its services are reachable, e.g.:
#
#   modules.services.interfaces = [ config.services.tailscale.interfaceName ];
#
# The default is empty: an enabled service is reachable only from this machine
# until a host chooses where to expose it.  Protocols that need the open
# network (BitTorrent peers, AirPlay/mDNS discovery) still open their own
# ports globally, and say so where they do.

with lib;
with lib.my;
{
  options.modules.services.interfaces = mkOpt (types.listOf types.str) [ ];
}
