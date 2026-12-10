{ config, inputs, lib, pkgs, ... }:

# A personal Rex server: terminal sessions that outlive the client.
#
# It runs as the primary user and listens only on a Unix socket, so clients
# reach it over SSH with the keys or Tailscale identity they already have:
#
#   rex -S ssh://jake@work ls
#
# Upgrades do not restart a running server, since that ends its sessions. Run
# `systemctl --user restart rex` on the host to move it to the new version.

with lib;
with lib.my;
let
  cfg = config.modules.services.rex;
  package = inputs.rex.packages.${pkgs.stdenv.hostPlatform.system}.rex;
in {
  options.modules.services.rex.enable = mkBoolOpt false;

  config = mkIf cfg.enable {
    assertions = [
      { assertion = config.modules.services.ssh.enable; message = "modules.services.rex is reached over SSH"; }
    ];

    # Start at boot and keep sessions alive with nobody logged in.
    user.linger = true;

    home-manager.users.${config.user.name} = {
      imports = [ inputs.rex.homeManagerModules.default ];
      services.rex.enable = true;
      # Home Manager does not own ~/.ssh/config; the guard is included below.
      programs.rex.sshGuard = false;
    };

    # Keep SSH from sending TERM=xterm-rex to hosts that don't know it.
    programs.ssh.extraConfig = mkBefore ''
      Include ${package}/share/rex/ssh_config.d/50-rex.conf
    '';
  };
}
