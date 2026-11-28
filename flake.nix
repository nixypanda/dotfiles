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
    stremio-local-debrid = {
      url = "github:nixypanda/stremio-local-debrid/main";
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
    calco = {
      url = "git+ssh://git@github.com/nixypanda/calco.git";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    onepacerr-ui = {
      url = "git+ssh://git@github.com/nixypanda/onepacerr-ui.git";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    hedger = {
      url = "git+ssh://git@github.com/nixypanda/hedger.git";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    codect = {
      url = "git+ssh://git@github.com/nixypanda/codect.git";
      inputs.nixpkgs.follows = "nixpkgs";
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
    # OpenCode TUI plugin that reports done and error states to Rex over
    # OSC 7501. Consumed as a plain source tree by modules/home/opencode.
    opencode-rex-status = {
      url = "github:martinmiglio/opencode-rex-status";
      flake = false;
    };
    # Applying the configuration happens from the.dotfiles directory so the
    # relative path is defined accordingly. This has potential of causing issues.
    vim-plugins = {
      url = "path:/Users/nixypanda/.dotfiles/pkgs/vim-plugins";
    };
  };
  outputs =
    {
      nur,
      vim-plugins,
      nixpkgs,
      home-manager,
      agenix,
      darwin,
      nixarr,
      stremio-local-debrid,
      rex,
      calco,
      onepacerr-ui,
      hedger,
      codect,
      nu-program-status,
      opencode-rex-status,
      nowplaying-cli-src,
      ropify-src,
      ...
    }:
    let
      inherit (nixpkgs) lib;
      agenixOverlay = final: _: { agenix = agenix.packages.${final.stdenv.hostPlatform.system}.default; };
      sourceOverlay = final: _: {
        nowplaying-cli = final.callPackage ./pkgs/nowplaying-cli.nix { src = nowplaying-cli-src; };
        ropify = final.callPackage ./pkgs/ropecli.nix { src = ropify-src; };
      };

      # Evaluate dependency fetchers on the updater's native platform, even for
      # applications deployed only on Linux. Do not build the Linux apps on macOS.
      updatePackages =
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
        in
        {
          hledger-lsp = pkgs.callPackage ./pkgs/hledger-lsp.nix { };
          soulsync = pkgs.callPackage ./pkgs/soulsync { };
          # nix-update's lockfile generator builds only an unpacked source
          # staging derivation. Permit that step on the updater's platform.
          onepacerr = (pkgs.callPackage ./pkgs/onepacerr { }).overrideAttrs (old: {
            meta = old.meta // {
              platforms = [ system ];
            };
          });
          bookorbit = pkgs.callPackage ./pkgs/bookorbit { };
        };

      # These overlays are scoped to the Home Manager package set. nix-darwin
      # intentionally keeps plain nixpkgs for system configuration.
      darwinOverlays = [
        agenixOverlay
        sourceOverlay
        nur.overlays.default
        vim-plugins.overlay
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
              calco
              codect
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
            inherit onepacerr-ui;
            bookorbit = nixpkgs.legacyPackages.x86_64-linux.callPackage ./pkgs/bookorbit { };
          };
          modules = [
            ./hosts/${name}/configuration.nix
            agenix.nixosModules.default
            nixarr.nixosModules.default
            stremio-local-debrid.nixosModules.default
            rex.nixosModules.default
            calco.nixosModules.default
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
                sourceOverlay
                vim-plugins.overlay
              ];
            }
          ];
        };
    in
    {
      hosts = hostRegistry;

      inherit hostAliases;

      # Explicit updater paths keep dependency fetchers native to this machine.
      legacyPackages = lib.genAttrs [ "aarch64-darwin" "x86_64-linux" ] updatePackages;

      homeConfigurations = lib.mapAttrs mkDarwinHome darwinHosts;

      darwinConfigurations = lib.mapAttrs mkDarwinSystem darwinHosts;

      nixosConfigurations = lib.mapAttrs mkNixos (hostsOf "nixos");

      # Exposed for build tests. The package itself is defined under pkgs/soulsync.
      packages = {
        x86_64-linux = {
          soulsync = nixpkgs.legacyPackages.x86_64-linux.callPackage ./pkgs/soulsync { };
          bookorbit = nixpkgs.legacyPackages.x86_64-linux.callPackage ./pkgs/bookorbit { };
        };
      };
    };
}
