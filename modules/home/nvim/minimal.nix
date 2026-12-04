{ pkgs, colorscheme, ... }:
{
  programs.neovim = {
    enable = true;
    withRuby = true;
    withPython3 = true;
    plugins = with pkgs.vimPlugins; [
      pkgs.vimPlugins.${colorscheme.vim-plugin}

      {
        plugin = nvim-treesitter.withPlugins (
          plugins: with plugins; [
            bash
            json
            lua
            markdown
            markdown-inline
            nix
            yaml
          ]
        );
        type = "lua";
        config = # lua
          ''
            vim.api.nvim_create_autocmd("FileType", {
              callback = function(args)
                pcall(vim.treesitter.start, args.buf)
              end,
            })
          '';
      }
    ];
    initLua = import ./theme.nix colorscheme;
  };
}
