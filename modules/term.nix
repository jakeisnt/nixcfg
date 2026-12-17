{ config, lib, pkgs, ... }:

with lib;
with lib.my;
{
  config = {
    env.TERMINAL = "ghostty";
    # Without a desktop, keep only Ghostty's terminfo for SSH sessions from it.
    user.packages = with pkgs;
      [ (if config.modules.desktop.sway.enable then ghostty else ghostty.terminfo) ];
    home.configFile = {
      "ghostty/config".source = mkOutOfStoreSymlink "${configDir}/ghostty/config";
    };
  };
}
