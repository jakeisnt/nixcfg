{ config, options, pkgs, lib, ... }:

with lib;
with lib.my;
let cfg = config.modules.shell.onepassword;
in {
  options.modules.shell.onepassword = with types; {
    enable = mkBoolOpt false;
  };

  # The NixOS module installs `op` behind a setgid wrapper, which the
  # 1Password desktop app needs before it will unlock the CLI.
  config = mkIf cfg.enable {
    programs._1password.enable = true;
  };
}
