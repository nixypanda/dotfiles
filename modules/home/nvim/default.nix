{
  pkgs,
  colorscheme,
  codect,
  ...
}:
let
  python_with_debugpy = pkgs.python3.withPackages (ps: with ps; [ debugpy ]);
in
{
  xdg.configFile = {
    "nvim/lua/core".source = ./lua/core;
    "nvim/lua/common.lua".source = ./lua/common.lua;
    "nvim/lua/nix_injected.lua".text = # lua
      ''
        return {
             dap_python_with_debugpy = "${python_with_debugpy}",
             rustaceanvim_codelldb_path = "${pkgs.vscode-extensions.vadimcn.vscode-lldb}/share/vscode/extensions/vadimcn.vscode-lldb/adapter/codelldb",
             rustaceanvim_liblldb_path = "${pkgs.vscode-extensions.vadimcn.vscode-lldb}/share/vscode/extensions/vadimcn.vscode-lldb/lldb/lib/liblldb${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}",
        }
      '';
    "nvim/ftplugin/nix.lua".text = # lua
      ''
        vim.opt_local.tabstop = 2
        vim.opt_local.shiftwidth = 2
        vim.opt_local.expandtab = true
      '';
  };
  programs.neovim = {
    enable = true;
    viAlias = true;
    withRuby = true;
    withPython3 = true;

    plugins =
      let
        # Home Manager loads non-optional plugin configs eagerly; `optional` lets lz.n
        # lazy-load them.
        plug = name: config: {
          plugin = name;
          type = "lua";
          config =
            if builtins.typeOf config == "string" then
              config
            else if builtins.typeOf config == "path" then
              builtins.readFile config
            else
              builtins.throw "invalid config type";
        };
        plug_dep = name: {
          plugin = name;
          optional = true;
        };
        lazy_plug = name: config: (plug name config) // { optional = true; };
        codect-nvim = codect.packages.${pkgs.stdenv.hostPlatform.system}.codect-nvim;
      in
      with pkgs.vimPlugins;
      [
        # Setup the plugin that can lazy load others
        lz-n
        nvim-nio
        plenary-nvim

        # Appearance
        (plug indent-blankline-nvim ./lua/indent-blankline.lua)
        (plug lualine-nvim ./lua/lualine.lua)
        nvim-web-devicons
        (plug statuscol-nvim ./lua/statuscol.lua)
        (lazy_plug nvim-tree-lua ./lua/nvim-tree.lua)

        # Theme plugin, selected by `colorscheme` (see modules/home/theme.nix).
        pkgs.vimPlugins.${colorscheme.vim-plugin}

        # DAP
        (lazy_plug nvim-dap ./lua/dap.lua)
        (plug_dep nvim-dap-view)
        (plug_dep nvim-dap-python)

        # Fuzzy Finder
        (lazy_plug telescope-nvim ./lua/telescope.lua)
        (plug_dep telescope-fzf-native-nvim)
        (plug_dep telescope-ui-select-nvim)

        # Git
        # Semantic views (codect)
        (plug codect-nvim ./lua/codect.lua)
        (plug gitsigns-nvim ./lua/gitsigns.lua)
        (lazy_plug diffview-nvim ./lua/diffview.lua)

        # Keymaps
        (plug which-key-nvim ./lua/which-key.lua)

        # navigation
        (plug nvim-bqf ''require("bqf").setup()'')

        # Programming: LSP
        (lazy_plug nvim-lspconfig ./lua/lspconfig.lua)
        (plug_dep SchemaStore-nvim)
        (lazy_plug nvim-lint ./lua/lint.lua)
        (lazy_plug conform-nvim ./lua/conform.lua)

        # Programming: Treesitter
        {
          plugin = nvim-treesitter.withPlugins (
            plugins: with plugins; [
              bash
              dockerfile
              elm
              haskell
              json
              kdl
              ledger
              lua
              markdown
              markdown-inline
              nix
              nu
              python
              regex
              rust
              sql
              swift
              toml
              vimdoc
              yaml
            ]
          );
          type = "lua";
          config = builtins.readFile ./lua/treesitter.lua;
        }

        # Programming: Language support
        (plug rustaceanvim ./lua/rustaceanvim.lua)
        (plug haskell-tools-nvim ./lua/haskell-tools.lua)

        # Programming: Autocompletion setup
        (lazy_plug blink-cmp ./lua/blink.lua)
        (plug_dep blink-compat)
        (plug_dep friendly-snippets)

        # Programming: Testing
        (lazy_plug neotest ./lua/neotest.lua)
        (plug_dep neotest-python)
        (plug_dep neotest-haskell)

        # Text objects
        (plug nvim-surround "require('nvim-surround').setup {}")

        # Webdev: Database
        (plug_dep vim-dotenv)
        (plug_dep vim-dadbod)
        (lazy_plug vim-dadbod-ui ./lua/dadbod.lua)
        (plug_dep vim-dadbod-completion)
        (plug_dep nvim-dadbod-ssh)

        # File specific plugins
        (lazy_plug render-markdown-nvim ./lua/render-markdown.lua)
      ];

    initLua = # lua
      ''
        ${builtins.readFile ./lua/base.lua}
        ${import ./theme.nix colorscheme}

      '';
  };

  home = {
    sessionVariables.NIXD_FLAGS = "-log=error";
    packages = with pkgs; [
      vim-startuptime
    ];

  };
}
