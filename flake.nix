{
  description = "Home manager flake";
  inputs = {
    # Track nixpkgs unstable for both macOS and NixOS.
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    home-manager = {
      url = "github:nix-community/home-manager/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nur = {
      url = "github:nix-community/NUR";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixarr = {
      url = "github:nix-media-server/nixarr";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    stremio-debrief = {
      url = "github:nixypanda/stremio-debrief/main";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/snapshot.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    darwin = {
      url = "github:nix-darwin/nix-darwin/master";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Not used directly: shared so the Rust projects below don't each lock their own.
    flake-utils.url = "github:numtide/flake-utils";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    calco = {
      url = "git+ssh://git@github.com/nixypanda/calco.git";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        rust-overlay.follows = "rust-overlay";
      };
    };
    stretchco = {
      url = "git+ssh://git@github.com/nixypanda/StretchCo.git";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        rust-overlay.follows = "rust-overlay";
      };
    };
    pacekeeper = {
      url = "git+ssh://git@github.com/nixypanda/pacekeeper.git";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        flake-utils.follows = "flake-utils";
        rust-overlay.follows = "rust-overlay";
      };
    };
    hedger = {
      url = "git+ssh://git@github.com/nixypanda/hedger.git";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    codect = {
      url = "git+ssh://git@github.com/nixypanda/codect.git";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        rust-overlay.follows = "rust-overlay";
      };
    };
    co-installer = {
      url = "git+ssh://git@github.com/nixypanda/co-installer.git";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        rust-overlay.follows = "rust-overlay";
      };
    };
    nu-program-status = {
      url = "github:nixypanda/nu-program-status";
      flake = false;
    };
    nowplaying-cli-src = {
      url = "github:kirtan-shah/nowplaying-cli";
      flake = false;
    };
    ropify-src = {
      url = "github:nixypanda/ropify";
      flake = false;
    };
    vim-dadbod-ssh-src = {
      url = "github:pbogut/vim-dadbod-ssh";
      flake = false;
    };
    tokyonight-merino-src = {
      url = "github:LosFarmosCTL/tokyonight-merino.nvim";
      flake = false;
    };
    # OpenCode TUI plugin that reports done and error states to Rex over
    # OSC 7501. Consumed as a plain source tree by modules/home/opencode.
    opencode-rex-status = {
      url = "github:martinmiglio/opencode-rex-status";
      flake = false;
    };
  };
  outputs =
    {
      nur,
      nixpkgs,
      home-manager,
      agenix,
      darwin,
      nixarr,
      stremio-debrief,
      rex,
      calco,
      stretchco,
      pacekeeper,
      hedger,
      codect,
      co-installer,
      nu-program-status,
      opencode-rex-status,
      nowplaying-cli-src,
      ropify-src,
      vim-dadbod-ssh-src,
      tokyonight-merino-src,
      ...
    }:
    let
      inherit (nixpkgs) lib;
      agenixOverlay = final: _: { agenix = agenix.packages.${final.stdenv.hostPlatform.system}.default; };
      localPackages = import ./pkgs {
        inherit
          nowplaying-cli-src
          ropify-src
          vim-dadbod-ssh-src
          tokyonight-merino-src
          ;
      };

      # These overlays are scoped to the Home Manager package set. nix-darwin
      # intentionally keeps plain nixpkgs for system configuration.
      darwinOverlays = [
        agenixOverlay
        localPackages
        nur.overlays.default
      ];

      # Single source of truth for every machine this flake manages. The
      # justfile reads `hosts` and `hostAliases`, so adding a host does not
      # require a new recipe.
      hostRegistry = {
        srt-l03-shire = {
          platform = "darwin";
          system = "aarch64-darwin";
          user = "nixypanda";
          aliases = [ "shire" ];
        };
        srt-n01-rivendell = {
          platform = "nixos";
          system = "x86_64-linux";
          user = "nixypanda";
          aliases = [ "rivendell" ];
        };
      };

      # Every system the flake's package outputs are generated for.
      systems = lib.unique (lib.mapAttrsToList (_: host: host.system) hostRegistry);

      hostsOf = platform: lib.filterAttrs (_: host: host.platform == platform) hostRegistry;

      # Flat alias -> canonical-name map for CLI lookup: `shire` and
      # `srt-l03-shire` both resolve to `srt-l03-shire`.
      hostAliases = lib.listToAttrs (
        lib.concatLists (
          lib.mapAttrsToList (
            name: host: map (alias: lib.nameValuePair alias name) ([ name ] ++ host.aliases)
          ) hostRegistry
        )
      );

      # Darwin hosts mapped to the system each builds for. Shared config lives
      # in modules/, composed by the workstation profile; a host directory
      # holds only what is genuinely host-specific.
      darwinHosts = lib.mapAttrs (_: host: host.system) (hostsOf "darwin");

      mkDarwinHome =
        name: system:
        home-manager.lib.homeManagerConfiguration {
          pkgs = nixpkgs.legacyPackages.${system}.extend (lib.composeManyExtensions darwinOverlays);
          extraSpecialArgs = {
            inherit
              codect
              co-installer
              nu-program-status
              opencode-rex-status
              ;
          };
          modules = [
            ./hosts/${name}/home.nix
          ];
        };

      mkDarwinSystem =
        name: system:
        darwin.lib.darwinSystem {
          pkgs = nixpkgs.legacyPackages.${system};
          modules = [
            ./hosts/${name}/configuration.nix
          ];
        };

      mkNixos =
        name: host:
        nixpkgs.lib.nixosSystem {
          inherit (host) system;
          specialArgs = {
            inherit pacekeeper;
          };
          modules = [
            ./hosts/${name}/configuration.nix
            agenix.nixosModules.default
            nixarr.nixosModules.default
            stremio-debrief.nixosModules.default
            rex.nixosModules.default
            calco.nixosModules.default
            stretchco.nixosModules.default
            pacekeeper.nixosModules.default
            hedger.nixosModules.default
            home-manager.nixosModules.home-manager
            {
              home-manager = {
                useGlobalPkgs = true;
                useUserPackages = true;
                users.${host.user} = import ./hosts/${name}/home.nix;
              };
            }
            {
              nixpkgs.overlays = [
                agenixOverlay
                localPackages
              ];
            }
          ];
        };
    in
    {
      hosts = hostRegistry;

      inherit hostAliases;

      homeConfigurations = lib.mapAttrs mkDarwinHome darwinHosts;

      darwinConfigurations = lib.mapAttrs mkDarwinSystem darwinHosts;

      nixosConfigurations = lib.mapAttrs mkNixos (hostsOf "nixos");

      # Every package the repository defines, filtered to those available on
      # each system the host registry uses. vimPlugins is an attribute set of
      # plugins, not a package, so it is excluded here.
      packages = lib.genAttrs systems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system}.extend localPackages;
          names = lib.attrNames (lib.filterAttrs (_: lib.isDerivation) (localPackages pkgs pkgs));
        in
        lib.filterAttrs (_: lib.meta.availableOn pkgs.stdenv.hostPlatform) (lib.getAttrs names pkgs)
      );
    };
}
