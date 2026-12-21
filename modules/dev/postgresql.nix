{ config, lib, pkgs, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.dev.postgresql;
  tailscale = config.services.tailscale;
  user = config.user.name;
  # Generated on first start and kept outside this public repository.  If
  # it is lost, a new one is generated and the laptop needs the new copy.
  passwordFile = "/var/lib/postgresql-tailnet/password";
in {
  options.modules.dev.postgresql = {
    enable = mkBoolOpt false;
    # Let other machines on the tailnet (never the open internet) use this
    # database as the user, with the password in `passwordFile`, so a laptop
    # can share it.  On wherever Tailscale is; off: only this machine.
    tailnet = mkBoolOpt config.services.tailscale.enable;
  };

  config = mkIf cfg.enable {
    # Applications on this machine, such as Improvin, connect through
    # PostgreSQL's Unix socket or localhost; with `tailnet`, so can machines
    # on the tailnet, with a password.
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

    # Give the user a password for tailnet logins.  It is created once, and
    # set again on every start, so the role and the file always agree.
    systemd.services.postgresql-tailnet-password = mkIf cfg.tailnet {
      description = "Password for PostgreSQL logins from the tailnet";
      after = [ "postgresql-setup.service" ];
      requires = [ "postgresql-setup.service" ];
      wantedBy = [ "multi-user.target" ];
      path = [ config.services.postgresql.package pkgs.coreutils pkgs.util-linux ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        StateDirectory = "postgresql-tailnet";
        StateDirectoryMode = "0700";
        UMask = "0077";
      };
      script = ''
        if [ ! -s ${passwordFile} ]; then
          head -c 24 /dev/urandom | base64 | tr -d '/+=' > ${passwordFile}
        fi
        chown ${user} ${passwordFile} "$(dirname ${passwordFile})"
        chmod 0400 ${passwordFile}
        # Through stdin, so the password never appears in a process list.
        echo "ALTER ROLE \"${user}\" PASSWORD '$(cat ${passwordFile})';" \
          | runuser -u postgres -- psql --quiet --no-psqlrc -v ON_ERROR_STOP=1 -d postgres
      '';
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
