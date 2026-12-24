{ pkgs, ... }:

{
  home.packages = with pkgs; [
    # Docker
    docker
    docker-compose
    hadolint
    ropify

    # Rust
    rust-analyzer
    rustfmt
    clippy

    # Haskell
    ghc
    haskellPackages.haskell-language-server
    haskellPackages.hoogle
    haskellPackages.fast-tags
    haskellPackages.cabal-gild
    haskellPackages.hlint

    # Python
    (python3.withPackages (
      ps: with ps; [
        setuptools
        pip
      ]
    ))
    ruff

    # Shell
    shellcheck
    shfmt
    bash-language-server

    # Docker (language server)
    dockerfile-language-server

    # HTML/CSS/JS
    biome # vscode-langservers-extracted, typescript-language-server, prettier

    # Lua
    lua-language-server
    stylua

    # Make
    neocmakelsp # cmake-language-server

    # Nix
    nixd
    deadnix
    statix
    nixfmt

    # Elm
    elmPackages.elm-language-server
    elmPackages.elm-format

    # TOML
    taplo

    # YAML
    yaml-language-server
    yamllint
    yamlfmt # prettier (yaml)

    # SQL
    postgresql

    # Git / Build tools
    just
  ];
}
