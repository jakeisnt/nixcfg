# xdg.nix
#
# Set up and enforce XDG compliance. Other modules will take care of their own,
# but this takes care of the general cases.
{ config, home-manager, ... }:
let
  home = config.users.users.${config.user.name}.home;
in {
  ### A tidy $HOME is a tidy mind
  home-manager.users.${config.user.name}.xdg = {
    enable = true;
    # Lowercase user directories (~/downloads, not ~/Downloads).  The file
    # ~/.config/user-dirs.dirs is what browsers and portals read; the session
    # variables below match it.
    userDirs = {
      enable = true;
      setSessionVariables = false;
      desktop = "${home}/desktop";
      documents = "${home}/documents";
      download = "${home}/downloads";
      music = "${home}/music";
      pictures = "${home}/pictures";
      projects = "${home}/projects";
      publicShare = "${home}/public";
      templates = "${home}/templates";
      videos = "${home}/videos";
    };
  };
  # Create only the downloads folder; the rest appear when something uses them.
  systemd.tmpfiles.rules = [
    "d ${home}/downloads 0755 ${config.user.name} users -"
  ];

  environment = {
    sessionVariables = {
      # These are the defaults, and xdg.enable does set them, but due to load
      # order, they're not set before environment.variables are set, which could
      # cause race conditions.
      XDG_CACHE_HOME = "$HOME/.cache";
      XDG_CONFIG_HOME = "$HOME/.config";
      XDG_DATA_HOME = "$HOME/.local/share";
      XDG_BIN_HOME = "$HOME/.local/bin";

      # Match xdg.userDirs above.
      XDG_DESKTOP_DIR = "$HOME/desktop";
      XDG_DOWNLOAD_DIR = "$HOME/downloads";
      XDG_DOWNLOADS_DIR = "$HOME/downloads";
      XDG_PICTURES_DIR = "$HOME/pictures";
      XDG_MUSIC_DIR = "$HOME/music";
    };
    variables = {
      # Conform more programs to XDG conventions. The rest are handled by their
      # respective modules.
      __GL_SHADER_DISK_CACHE_PATH = "$XDG_CACHE_HOME/nv";
      ASPELL_CONF = ''
        per-conf $XDG_CONFIG_HOME/aspell/aspell.conf;
        personal $XDG_CONFIG_HOME/aspell/en_US.pws;
        repl $XDG_CONFIG_HOME/aspell/en.prepl;
      '';
      CUDA_CACHE_PATH = "$XDG_CACHE_HOME/nv";
      HISTFILE = "$XDG_DATA_HOME/bash/history";
      INPUTRC = "$XDG_CONFIG_HOME/readline/inputrc";
      LESSHISTFILE = "$XDG_CACHE_HOME/lesshst";
      # WGETRC = "$XDG_CONFIG_HOME/wgetrc"; -- I don't use this

      # Tools I don't use
      # SUBVERSION_HOME = "$XDG_CONFIG_HOME/subversion";
      # BZRPATH         = "$XDG_CONFIG_HOME/bazaar";
      # BZR_PLUGIN_PATH = "$XDG_DATA_HOME/bazaar";
      # BZR_HOME        = "$XDG_CACHE_HOME/bazaar";
      # ICEAUTHORITY    = "$XDG_CACHE_HOME/ICEauthority";
    };

    # Move ~/.Xauthority out of $HOME (setting XAUTHORITY early isn't enough)
    extraInit = ''
      export XAUTHORITY=/tmp/Xauthority
      [ -e ~/.Xauthority ] && mv -f ~/.Xauthority "$XAUTHORITY"
    '';

  };
}
