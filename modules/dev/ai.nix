# modules/dev/ai.nix --- AI coding assistants
#
# Bun, Codex, and Claude Code.

{ config, options, lib, pkgs, ... }:

with lib;
with lib.my;
let cfg = config.modules.dev.ai;
in {
  options.modules.dev.ai = {
    enable = mkBoolOpt false;
    codex.enable = mkBoolOpt true;
    claude.enable = mkBoolOpt true;
  };

  config = mkIf cfg.enable {
    user.packages = with pkgs;
      [ bun ]
      ++ (optionals cfg.codex.enable [ unstable.codex ])
      ++ (optionals cfg.claude.enable [ unstable.claude-code ]);

    # Global Claude instructions, tracked in this repository.  Link to the
    # checkout rather than the store so `/memory` edits stay writable.
    home-manager.users.${config.user.name} = mkIf cfg.claude.enable ({ config, ... }: {
      home.file.".claude/CLAUDE.md".source =
        config.lib.file.mkOutOfStoreSymlink "/etc/nixos/config/claude/CLAUDE.md";
    });
  };
}
