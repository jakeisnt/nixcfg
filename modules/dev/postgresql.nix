{ config, lib, pkgs, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.dev.postgresql;
  tailscale = config.services.tailscale;
  user = config.user.name;
in {
  options.modules.dev.postgresql = {
    enable = mkBoolOpt false;
    # Let other machines on the tailnet use this database, with a password, so
    # a laptop can share it (`sid db expose` sets the password and prints the
    # laptop's settings).  Off: only this machine can connect.
    tailnet = mkBoolOpt false;
  };

  config = mkIf cfg.enable {
    # Keep the database local by default; applications on this machine, such
    # as Improvin, can connect through PostgreSQL's Unix socket or localhost.
    services.postgresql = {
      enable = true;
      # The legacy `pkgs.postgresql` alias in this configuration resolves to
      # PostgreSQL 11, which has been removed from the current nixpkgs.
      package = pkgs.postgresql_18;

      # Improvin's database dumps use PostGIS.
      extensions = ps: [ ps.postgis ];

      # `sid dump switch` connects as this user to drop and recreate the local
      # database, and only a superuser can create the PostGIS extension.
      ensureUsers = [{
        name = user;
        ensureClauses = {
          login = true;
          superuser = true;
        };
      }];

      # This is a local development database.  Permit passwordless connections
      # only through its Unix socket and loopback interfaces.  With `tailnet`,
      # PostgreSQL listens on every interface, but the firewall opens its port
      # on the Tailscale interface alone, and only Tailscale's address ranges
      # may log in, with a password.  Any other address matches no rule and is
      # rejected.
      enableTCPIP = cfg.tailnet;
      authentication = mkForce (''
        local all all trust
        host  all all 127.0.0.1/32 trust
        host  all all ::1/128      trust
      '' + optionalString cfg.tailnet ''
        host  all ${user} 100.64.0.0/10       scram-sha-256
        host  all ${user} fd7a:115c:a1e0::/48 scram-sha-256
      '');
    };

    networking.firewall.interfaces = mkIf cfg.tailnet {
      ${tailscale.interfaceName}.allowedTCPPorts = [ config.services.postgresql.settings.port ];
    };

    assertions = [{
      assertion = !cfg.tailnet || tailscale.enable;
      message = "modules.dev.postgresql.tailnet needs services.tailscale.enable.";
    }];

    # `services.postgresql` provides the daemon, while this makes `psql` and
    # the other client/admin tools available in development shells.
    user.packages = [ pkgs.postgresql_18 ];
  };
}
