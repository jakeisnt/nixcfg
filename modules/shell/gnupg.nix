{ config, options, lib, pkgs, ... }:

with lib;
with lib.my;
let cfg = config.modules.shell.gnupg;
in {
  options.modules.shell.gnupg = with types; {
    enable = mkBoolOpt false;
    gui = mkBoolOpt false;
    cacheTTL = mkOpt int 3600; # 1hr
  };

  config = mkIf cfg.enable ({
    environment.variables.GNUPGHOME = "$XDG_CONFIG_HOME/gnupg";
    programs.gnupg.agent.enable = true;
    user.packages = with pkgs; [
      tomb
      # The Emacs variant also supplies the curses and tty frontends.
      pinentry-emacs
    ];

    home.configFile."gnupg/gpg.conf" = {
      text = ''
        pinentry-mode loopback
      '';
    };
    home.configFile."gnupg/gpg-agent.conf" = {
      text = ''
        allow-emacs-pinentry
        allow-loopback-pinentry
        enable-ssh-support
        pinentry-program ${if true then pkgs.pinentry-emacs else (if cfg.gui then pkgs.pinentry-gnome else pkgs.pinentry-curses)}/bin/pinentry
        default-cache-ttl ${toString cfg.cacheTTL}
        max-cache-ttl ${toString cfg.cacheTTL}
      '';
    };

    # Home Manager creates GNUPGHOME world-readable when it links the files
    # above; gpg warns about that ("unsafe permissions on homedir").
    home-manager.users.${config.user.name} = { config, lib, ... }: {
      home.activation.gnupgPermissions = lib.hm.dag.entryAfter [ "linkGeneration" ] ''
        $DRY_RUN_CMD chmod 700 ${lib.escapeShellArg "${config.xdg.configHome}/gnupg"}
      '';
    };
  } // optionalAttrs (hasAttrByPath [ "programs" "gnupg" "agent" "pinentryPackage" ] options) {
    # HACK Without this config file you get "No pinentry program" on 20.03.
    #      programs.gnupg.agent.pinentryFlavor doesn't appear to work, and this
    #      is cleaner than overriding the systemd unit.
    # pinentry-program ${pkgs.pinentry.curses}/bin/pinentry
    # TODO: this may not line up with emacs
    programs.gnupg.agent.pinentryPackage = pkgs.emacs;
  });
}
