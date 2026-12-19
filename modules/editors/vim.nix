{ config, options, lib, pkgs, uPkgs, inputs, ... }:

with lib;
with lib.my;
let
  cfg = config.modules.editors.vim;
  launchNvim = "nvim -u ~/.config/nvim/init.lua";

  # nvim-treesitter (main) with every grammar and its matching queries,
  # merged into one plugin directory. Grammars ship as separate plugins
  # (each depending on its query plugin), so walk the dependency tree.
  treesitter = pkgs.unstable.vimPlugins.nvim-treesitter.withAllGrammars;
  pluginClosure = p: [ p ] ++ concatMap pluginClosure (p.dependencies or [ ]);
  treesitterWithGrammars = pkgs.symlinkJoin {
    name = "nvim-treesitter-with-grammars-${treesitter.version}";
    paths = unique (pluginClosure treesitter);
  };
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

    # Loaded by the nvim config's lazy spec when present; otherwise it
    # falls back to a git checkout that compiles parsers on demand.
    home.dataFile."nvim/nix/nvim-treesitter".source = treesitterWithGrammars;

    # The config is its own repository, edited in place.  Clone it on a fresh
    # machine over HTTPS (SSH keys may not be restored yet); push over SSH.
    home-manager.users.${config.user.name}.home.activation.nvimConfig =
      inputs.home-manager.lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        nvim_dir="$XDG_CONFIG_HOME/nvim"
        if [ ! -e "$nvim_dir/init.lua" ] && [ ! -e "$nvim_dir/.git" ]; then
          $DRY_RUN_CMD ${pkgs.git}/bin/git clone https://github.com/jakeisnt/vimrc.git "$nvim_dir"
          $DRY_RUN_CMD ${pkgs.git}/bin/git -C "$nvim_dir" remote set-url --push origin git@github.com:jakeisnt/vimrc.git
        fi
      '';

    # env.VIMINIT = "let \\$MYVIMRC='\\$XDG_CONFIG_HOME/nvim/init.lua' | source \\$MYVIMRC";

    environment.shellAliases = {
      nvim = launchNvim;
      vim = launchNvim;
      vi = launchNvim;
      v = launchNvim;
    };
  };
}
