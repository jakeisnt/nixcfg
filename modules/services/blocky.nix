# Blocky: a small, Nix-configured DNS server that blocks ads and trackers
# for every device that uses it.  Point the router's DHCP DNS at this host
# (LAN-wide), or set this host's tailnet IP as a Tailscale global nameserver
# (every tailnet device, anywhere).
#
# Pause blocking from this host for a site that breaks:
#   blocky blocking disable --duration 5m
#
# DNS (53) has to be reachable from the LAN, so it opens on every
# interface, not just `interfaces`; the host should sit behind NAT.  The HTTP
# API (pause/resume, refresh lists, metrics) opens only on `interfaces`.

{ config, lib, pkgs, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.services.blocky;
  apiPort = 4000;
in {
  options.modules.services.blocky = {
    enable = mkBoolOpt false;
    # Serve the HTTP API only on these interfaces; see interfaces.nix.
    interfaces = mkOpt (types.listOf types.str) config.modules.services.interfaces;
    # Extra local names, e.g. { "work.home" = "192.168.0.229"; }.
    hosts = mkOpt (types.attrsOf types.str) { };
  };

  config = mkIf cfg.enable {
    services.blocky = {
      enable = true;
      settings = {
        # The LAN hands out IPv6 addresses but has no IPv6 route out, so
        # dialing upstreams and list mirrors over IPv6 just fails.
        connectIPVersion = "v4";

        ports = {
          dns = 53;
          http = apiPort;
        };

        # Encrypted upstreams, so the ISP sees no DNS queries.  Blocky
        # takes the fastest answer from two of them per query.
        upstreams = {
          strategy = "parallel_best";
          groups.default = [
            "https://dns.quad9.net/dns-query"
            "https://cloudflare-dns.com/dns-query"
            "tcp-tls:dns.mullvad.net:853"
          ];
        };
        # Plain DNS only to resolve the upstreams' own hostnames.
        bootstrapDns = [
          { upstream = "tcp-tls:1.1.1.1:853"; }
          { upstream = "https://9.9.9.9/dns-query"; }
        ];

        blocking = {
          denylists = {
            # Ads, trackers, telemetry, and known malware/phishing domains.
            ads = [
              "https://raw.githubusercontent.com/hagezi/dns-blocklists/main/wildcard/pro-onlydomains.txt"
            ];
            threats = [
              "https://raw.githubusercontent.com/hagezi/dns-blocklists/main/wildcard/tif.medium-onlydomains.txt"
            ];
          };
          clientGroupsBlock.default = [ "ads" "threats" ];
          blockType = "zeroIp";
          blockTTL = "1m";
          loading = {
            refreshPeriod = "24h";
            # Answer queries right away; apply the lists once downloaded.
            strategy = "fast";
            downloads = {
              timeout = "1m";
              attempts = 5;
            };
          };
        };

        caching = {
          minTime = "5m";
          # Re-resolve popular names before they expire, so they stay fast.
          prefetching = true;
        };

        # Tailnet names (MagicDNS) and reverse lookups of tailnet addresses
        # still go to Tailscale.
        conditional.mapping = mkIf config.services.tailscale.enable {
          "ts.net" = "100.100.100.100";
          "100.in-addr.arpa" = "100.100.100.100";
        };

        customDNS.mapping = cfg.hosts;

        # One CSV per day in /var/log/blocky, kept a week: shows which device
        # asked for what, e.g. what a TV phones home to.
        queryLog = {
          type = "csv-client";
          target = "/var/log/blocky";
          logRetentionDays = 7;
        };

        prometheus.enable = true;
      };
    };

    environment.systemPackages = [ config.services.blocky.package ];

    networking.firewall = {
      allowedTCPPorts = [ 53 ];
      allowedUDPPorts = [ 53 ];
      interfaces = genAttrs cfg.interfaces (_: { allowedTCPPorts = [ apiPort ]; });
    };
  };
}
