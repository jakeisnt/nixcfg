{ config, options, pkgs, lib, inputs, ... }:

with lib;
with lib.my;
let cfg = config.modules.shell.nushell;
    loginInit = config.modules.shell.loginInit;
in {
  options.modules.shell.loginInit = with types; mkOpt' lines "" ''
    Shell commands to be run before the shell starts up. Assume POSIX-compatibility here.
   '';

  options.modules.shell.nushell = with types; {
    enable = mkBoolOpt false;
  };

  config = mkIf cfg.enable {
    # Fish remains the default interactive shell on hosts that enable both
    # modules. Nushell is still installed and configured, but nix-darwin (and
    # NixOS) require a single value for the user's login shell.
    users.users.${username}.shell = mkIf pkgs.stdenv.hostPlatform.isLinux pkgs.nushell;

    user.packages = with pkgs; [
      nushell
      starship
      bat
      # `p`, wrapped by the cd hook in config/nushell/config.nu.
      inputs.pm.packages.${pkgs.stdenv.hostPlatform.system}.default
    ];

    home.configFile = {
      "starship.toml".source = mkOutOfStoreSymlink "${configDir}/starship/starship.toml";
      # These may be symlinks left by an older checkout. Home Manager cannot
      # back up a conflicting symlink, so replacing the link is intentional.
      "nushell/config.nu" = {
        source = mkOutOfStoreSymlink "${configDir}/nushell/config.nu";
        force = true;
      };
      "nushell/login.nu".source = mkOutOfStoreSymlink "${configDir}/nushell/login.nu";
      "nushell/env.nu".source = mkOutOfStoreSymlink "${configDir}/nushell/env.nu";
    };
  };
}
