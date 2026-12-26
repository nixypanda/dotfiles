{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config) xdg;
  inherit (config.home) homeDirectory;

  common = import ../ai-common.nix { inherit lib pkgs; };

  personalDir = "${xdg.configHome}/claude";
  workDir = "${xdg.configHome}/claude-bh";
  workRoots = [
    "${homeDirectory}/Documents/uplift"
    "${homeDirectory}/Library/Mobile Documents/iCloud~md~obsidian/Documents/work-current"
  ];

  # Claude Code falls back to ~/.config/anthropic, which all config dirs share and
  # which holds the work login, so personal needs its own ANTHROPIC_CONFIG_DIR.
  # Exported so a nested claude keeps the account outside the work roots.
  accountRouter = pkgs.writeShellScript "claude-account-router" ''
    case "''${CLAUDE_ACCOUNT:-}" in
      bh | personal) ;;
      *)
        CLAUDE_ACCOUNT=personal
        case "$PWD/" in
          ${lib.concatMapStringsSep " | " (root: "${lib.escapeShellArg "${root}/"}*") workRoots})
            CLAUDE_ACCOUNT=bh
            ;;
        esac
        ;;
    esac
    if [ "$CLAUDE_ACCOUNT" = bh ]; then
      CLAUDE_CONFIG_DIR=${lib.escapeShellArg workDir}
      unset ANTHROPIC_CONFIG_DIR
    else
      CLAUDE_CONFIG_DIR=${lib.escapeShellArg personalDir}
      export ANTHROPIC_CONFIG_DIR=${lib.escapeShellArg "${xdg.configHome}/anthropic-personal"}
    fi
    export CLAUDE_ACCOUNT CLAUDE_CONFIG_DIR
    exec -a "$0" ${lib.getExe pkgs.claude-code} "$@"
  '';

  routedClaudeCode = pkgs.symlinkJoin {
    name = "claude-code-${pkgs.claude-code.version}";
    paths = [ pkgs.claude-code ];
    postBuild = ''
      rm "$out/bin/claude"
      ln -s ${accountRouter} "$out/bin/claude"
    '';
    inherit (pkgs.claude-code) version meta;
  };

  claudeBh = pkgs.writeShellScriptBin "claude-bh" ''
    CLAUDE_ACCOUNT=bh exec ${routedClaudeCode}/bin/claude "$@"
  '';

  # Mods in a config dir's skills folder auto-load, so each account gets its own copy.
  accountBadge =
    { label, color }:
    let
      json = pkgs.formats.json { };
    in
    pkgs.runCommand "claude-account-badge-${lib.toLower label}" { } ''
      install -Dm644 ${
        json.generate "plugin.json" {
          name = "account-badge";
          version = "0.1.0";
          description = "Account badge at the right end of the permission-mode row";
        }
      } $out/.claude-plugin/plugin.json
      install -Dm644 ${
        json.generate "hooks.json" { modules = [ "./register.tsx" ]; }
      } $out/hooks/hooks.json
      substitute ${./account-badge/register.tsx} $out/hooks/register.tsx \
        --subst-var-by label ${label} \
        --subst-var-by color ${color}
    '';

  playwrightMcp = {
    type = "stdio";
    command = builtins.head common.playwrightCommand;
    args = builtins.tail common.playwrightCommand;
  };

  personalMcpServers = {
    playwright = playwrightMcp;
    higgsfield = {
      type = "http";
      url = "https://mcp.higgsfield.ai/mcp";
    };
  };

  workMcpServers = {
    sentry = {
      type = "http";
      url = "https://mcp.sentry.dev/mcp";
    };
    atlassian = {
      type = "http";
      url = "https://mcp.atlassian.com/v2/mcp";
    };
    figma = {
      type = "http";
      url = "https://mcp.figma.com/mcp";
    };
    playwright = playwrightMcp;
  };

  # Home Manager only generates its MCP plugin for configDir. The name must stay `hm`:
  # tool names embed it (mcp__plugin_<name>_<server>__*).
  workMcpPlugin =
    let
      json = pkgs.formats.json { };
    in
    pkgs.runCommand "claude-code-bh-plugin" { } ''
      install -Dm644 ${json.generate "plugin.json" { name = "hm"; }} $out/.claude-plugin/plugin.json
      install -Dm644 ${json.generate "mcp.json" { mcpServers = workMcpServers; }} $out/.mcp.json
    '';

  # Home Manager only writes these into configDir; the work dir links back to them.
  workSkills = [
    "adv-review"
    "orchestrate"
    "pr-followup"
    "ship-pr"
    "test-audit"
  ];

  # Verbatim output of `rex skill setup`, which cannot write the store-managed
  # settings.json. `rex skill status` reports drift after a Rex update.
  rexHook = command: [
    {
      hooks = [
        {
          type = "command";
          command = "/bin/sh -c 'rex __internal ${command} 2>/dev/null || true'";
          timeout = 5;
        }
      ];
    }
  ];

  sharedManagedFiles = [
    "settings.json"
    "CLAUDE.md"
  ];
in
{
  home = {
    packages = [ claudeBh ];
    file =
      lib.listToAttrs (
        map (
          name:
          lib.nameValuePair "${workDir}/${name}" {
            source = config.lib.file.mkOutOfStoreSymlink "${personalDir}/${name}";
          }
        ) sharedManagedFiles
      )
      // {
        "${workDir}/skills/claude-code-home-manager".source = workMcpPlugin;
        "${workDir}/skills/account-badge".source = accountBadge {
          label = "WORK";
          color = "yellow";
        };
        "${workDir}/skills/rex".source = ./skills/rex;
        "${personalDir}/skills/rex".source = ./skills/rex;
        "${personalDir}/skills/account-badge".source = accountBadge {
          label = "PERSONAL";
          color = "green";
        };
      }
      # Work-only: they encode uplift conventions.
      // lib.listToAttrs (
        map (
          name: lib.nameValuePair "${workDir}/skills/${name}" { source = ./skills + "/${name}"; }
        ) workSkills
      );
  };

  programs.claude-code = {
    enable = true;
    package = routedClaudeCode;
    configDir = personalDir;

    context = ./CLAUDE.md;

    # Passed as --plugin-dir, so it coexists with the .claude.json Claude Code mutates.
    mcpServers = personalMcpServers;

    # Read-only store symlink: /model, /fast and /config changes do not persist.
    settings = {
      includeCoAuthoredBy = false;
      permissions.allow = [ "Bash(*)" ];
      model = "opus[1m]";
      extraKnownMarketplaces.claude-kit.source = {
        source = "github";
        repo = "JohnnyVizz/claude-kit";
      };
      enabledPlugins = {
        "typescript-lsp@claude-plugins-official" = true;
        "savvy-progress@claude-kit" = true;
      };
      hooks = {
        SessionStart = rexHook "session-start --agent claude --feature-session-naming=false";
        UserPromptSubmit = rexHook "prompt-submit --agent claude";
      };
      effortLevel = "medium";
      subagentPromptCacheTtl = "1h";
      preferredNotifChannel = "terminal_bell";
      tui = "fullscreen";
      voice = {
        enabled = true;
        mode = "hold";
      };
      # The Nix wrapper's macOS "system" cert store lacks the root for api.anthropic.com,
      # so verification fails when NIX_SSL_CERT_FILE is not inherited.
      env.NODE_EXTRA_CA_CERTS = common.caBundle;
    };
  };
}
