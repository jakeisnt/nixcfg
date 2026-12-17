{ config, options, lib, pkgs, uPkgs, inputs, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.editors.vim;
  launchNvim = "nvim -u ~/.config/nvim/init.lua";
in
{
  options.modules.editors.vim = { enable = mkBoolOpt false; };

  config = mkIf cfg.enable {
    programs.neovim = {
      enable = true;
      defaultEditor = false; # this is configured by me elsewhere
    };

    user.packages = with pkgs; [
        sqlite          # for coq nvim completion
        universal-ctags # for coq nvim completion
        # lua lsp for vim config
        lua-language-server
        # for nvim
        gcc
        # for copilot (and others?)
        nodejs
        # lazy.nvim rocks: uses system luarocks (skipping hererocks) and
        # checks for a Lua 5.1 interpreter. Expose it as lua5.1 so it does
        # not collide with the `lua` from modules.dev.lua.
        lua51Packages.luarocks
        (runCommand "lua5.1" { } ''
          mkdir -p $out/bin
          ln -s ${lua5_1}/bin/lua $out/bin/lua5.1
        '')
        # telescope extended finder
        fd
    ] ++ optional (!config.modules.dev.rust.enable) rust-analyzer; # rustaceanvim (rustup ships its own)

    modules.editors.tree-sitter.enable = true;

    # env.VIMINIT = "let \\$MYVIMRC='\\$XDG_CONFIG_HOME/nvim/init.lua' | source \\$MYVIMRC";

    environment.shellAliases = {
      nvim = launchNvim;
      vim = launchNvim;
      vi = launchNvim;
      v = launchNvim;
    };
  };
}
