# modules/dev/python.nix --- https://www.python.org/
#
# Python's ecosystem repulses me. The list of environment "managers" exhausts
# me. The Py2->3 transition make trainwrecks jealous. But SciPy, NumPy, iPython
# and Jupyter can have my babies. Every single one.

{ config, options, lib, pkgs, my, ... }:

with lib;
with lib.my;
let cfg = config.modules.dev.python;
in {
  options.modules.dev.python = {
    enable = mkBoolOpt false;
  };

  config = mkIf cfg.enable {
    user.packages = with pkgs; [
      # nixpkgs' default CPython, with a few packages in the same environment so
      # they are importable from it.
      (python3.withPackages (ps: with ps; [ pip ipython ]))
      # Project environments and dependencies; the Nix store is read-only, so
      # use uv (or `python -m venv`) rather than installing globally with pip.
      uv
    ];

    env.IPYTHONDIR      = "$XDG_CONFIG_HOME/ipython";
    env.PIP_CONFIG_FILE = "$XDG_CONFIG_HOME/pip/pip.conf";
    env.PIP_LOG_FILE    = "$XDG_DATA_HOME/pip/log";
    env.PYTHON_EGG_CACHE = "$XDG_CACHE_HOME/python-eggs";
    env.PYTHON_HISTORY  = "$XDG_DATA_HOME/python/history";
    env.JUPYTER_CONFIG_DIR = "$XDG_CONFIG_HOME/jupyter";

    environment.shellAliases = {
      py     = "python3";
      py3    = "python3";
      ipy    = "ipython --no-banner";
    };
  };
}
