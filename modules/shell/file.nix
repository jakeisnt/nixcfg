# fast terminal browsing
{ config, options, lib, pkgs, ... }:

with lib;
with lib.my;
let cfg = config.modules.shell.file;

# convenient interaction and support for lots of different types of files
in {
  options.modules.shell.file = { enable = mkBoolOpt false; };

  config = mkIf cfg.enable {
    user.packages = with pkgs; [
      joshuto # tui file browser
      poppler-utils # pdf preview
      ffmpegthumbnailer # video thumbnails
      bat # text file viewer
      mediainfo # image and video metadata viewer
    ] ++ optionals config.modules.desktop.sway.enable [
      # Graphical openers, only useful with a local desktop.
      xdg-utils # xdg-open is used a lot
      feh # image viewer
      zathura # pdf viewer
      mpv # video and audio player
    ];

    home.configFile = {
      "joshuto" = {
        source = "${configDir}/joshuto";
        recursive = true; # include all utils, config files, etc...
      };
    };
  };
}
