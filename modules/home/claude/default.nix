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

  # Each config dir gets its own Keychain login (the entry name hashes the
  # path), but Claude Code falls back to the Anthropic profile store
  # (~/.config/anthropic), which is shared across config dirs and holds the
  # work login. Personal therefore needs its own ANTHROPIC_CONFIG_DIR too;
  # work keeps the default so other Anthropic tools stay on the work login.
  # The choice is exported so a claude spawned from inside a session keeps
  # that account even when it runs from a directory outside the work roots.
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

  # A mod in a config dir's skills folder auto-loads, so each account gets its
  # own copy with the badge baked in rather than detecting the account at runtime.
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

  # Home Manager only generates its MCP plugin for configDir, so the work dir
  # gets a hand-built twin. It keeps the manifest name `hm` because Claude Code
  # namespaces tools as mcp__plugin_<name>_<server>__*, and existing
  # references to those tool names should keep working.
  workMcpPlugin =
    let
      json = pkgs.formats.json { };
    in
    pkgs.runCommand "claude-code-bh-plugin" { } ''
      install -Dm644 ${json.generate "plugin.json" { name = "hm"; }} $out/.claude-plugin/plugin.json
      install -Dm644 ${json.generate "mcp.json" { mcpServers = workMcpServers; }} $out/.mcp.json
    '';

  # Home Manager only writes these into configDir; the work dir links back to
  # them so both accounts share one declarative settings/context setup.
  workSkills = [
    "adv-review"
    "orchestrate"
    "pr-followup"
    "ship-pr"
    "test-audit"
  ];

  # Verbatim output of `rex skill setup`, which cannot write the store-managed
  # settings.json itself. `rex skill status` reports drift after a Rex update.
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
      # Work-only: they encode uplift conventions (learning docs, ai-reviewed
      # label, development base, Jira keys).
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

    # Written into a synthetic plugin dir passed as --plugin-dir, not into
    # .claude.json, so this coexists with the state file Claude Code mutates.
    mcpServers = personalMcpServers;

    # Whole-file store symlink, so Claude Code can no longer persist anything
    # here: /model, /fast and /config stop sticking. Change them by editing
    # this and rebuilding.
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
      # Ring the terminal bell on completion and permission prompts.
      # The terminal's settings determine how the alert is presented.
      preferredNotifChannel = "terminal_bell";
      tui = "fullscreen";
      # The Nix wrapper pins CLAUDE_CODE_CERT_STORE=system, and its macOS
      # "system" store only surfaces a handful of anchors, so api.anthropic.com
      # (GTS Root R4 -> GlobalSign) fails to verify when the wrapper does not
      # inherit NIX_SSL_CERT_FILE. Appending the Nix CA bundle here fixes that
      # for every launch path, including ones that bypass the shell.
      env.NODE_EXTRA_CA_CERTS = common.caBundle;
    };
  };
}
