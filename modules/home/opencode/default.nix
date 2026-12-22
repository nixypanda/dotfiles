{
  lib,
  pkgs,
  opencode-rex-status,
  co-installer,
  ...
}:
let
  common = import ../ai-common.nix { inherit lib pkgs; };

  inherit (common) caBundle;

  # macOS /tmp is a symlink to /private/tmp; explicit paths are canonicalized
  # before matching, so cover both spellings.
  tmpRules =
    lib.concatMap
      (
        dir:
        map
          (action: {
            inherit action;
            resource = "${dir}/*";
            effect = "allow";
          })
          [
            "external_directory"
            "read"
            "edit"
          ]
      )
      [
        "/tmp"
        "/private/tmp"
      ];

  # Paths outside the active project prompt for approval by default (the
  # `external_directory` base policy asks). Allow /tmp read+write and
  # /nix/store read-only. Global `permissions` are inherited by every agent,
  # but shipped agents append their own rules after them, so mirror the same
  # set into each tool-running agent. `title` and `summary` deny all actions
  # and never touch the filesystem, so they are left alone.
  permissions = tmpRules ++ [
    # The Nix store stays read-only.
    {
      action = "external_directory";
      resource = "/nix/store/*";
      effect = "allow";
    }
    {
      action = "read";
      resource = "/nix/store/*";
      effect = "allow";
    }
    {
      action = "edit";
      resource = "/nix/store/*";
      effect = "deny";
    }
  ];

  opencodeConfig = {
    "$schema" = "https://opencode.ai/config.json";
    inherit permissions;
    plugins = [
      "opencode-cache-hit@1.0.0"
      "${./plugins/no-rate-limit-retries}"
    ];
    mcp.servers = {
      playwright = {
        type = "local";
        command = common.playwrightCommand;
      };
      # Installs and re-signs the personal iOS apps; talks to its local daemon.
      co-installer = {
        type = "local";
        command = [
          (lib.getExe co-installer.packages.${pkgs.stdenv.hostPlatform.system}.default)
          "mcp"
        ];
      };
      # Soulbeet (Rivendell) music MCP; OAuth sign-in via /mcps on first use.
      soulbeet = {
        type = "remote";
        url = "https://srt-n01-rivendell.taila65e7f.ts.net:9481/mcp";
      };
      # The API key is created in CalCo's UI (read or read_write scope) and
      # supplied through the CALCO_MCP_API_KEY environment variable.
      calco = {
        type = "remote";
        url = "https://srt-n01-rivendell.taila65e7f.ts.net:9464/api/mcp";
        oauth = false;
        headers.Authorization = "Bearer {env:CALCO_MCP_API_KEY}";
      };
      # Scryer (Rivendell) media manager MCP; create an API key under
      # Settings -> Profile -> API keys and supply it through
      # SCRYER_MCP_API_KEY.
      scryer = {
        type = "remote";
        url = "https://srt-n01-rivendell.taila65e7f.ts.net:9471/mcp";
        oauth = false;
        headers.Authorization = "Bearer {env:SCRYER_MCP_API_KEY}";
      };
      # Home Assistant (Rivendell) MCP server; enable the Model Context
      # Protocol integration under Settings -> System -> AI first. HA's MCP
      # endpoint accepts a long-lived access token directly, so use the shared
      # admin token from private/ha-token.txt through HOME_ASSISTANT_TOKEN.
      home-assistant = {
        type = "remote";
        url = "https://srt-n01-rivendell.taila65e7f.ts.net:9477/api/mcp";
        oauth = false;
        headers.Authorization = "Bearer {env:HOME_ASSISTANT_TOKEN}";
      };
    };
    agents = {
      build.permissions = permissions;
      plan.permissions = permissions;
      general.permissions = permissions;
      explore.permissions = permissions;
    };
    # Claude Code reports no release dates or families for its models, so
    # OpenCode cannot collapse older generations. Hide them explicitly and
    # keep only the current Opus, Sonnet, Fable, and Haiku entries.
    providers.claude-agent.models =
      lib.genAttrs
        [
          "claude-opus-5-5"
          "claude-sonnet-5-5"
          "claude-fable-5-1"
          "claude-sonnet-5"
          "claude-opus-5"
          "claude-fable-5"
          "claude-opus-4-8"
          "claude-opus-4-7"
          "claude-opus-4-6"
          "claude-sonnet-4-6"
          "claude-haiku-4-5-20251001"
        ]
        (_: {
          disabled = true;
        });
  };
in
{
  home = {
    packages = [
      pkgs.opencode
      pkgs.playwright-mcp
    ];

    # Standalone servers inherit the shell environment; the shared service does
    # not, so persist its copy through OpenCode's CLI rather than owning service.json.
    sessionVariables.NODE_EXTRA_CA_CERTS = caBundle;
    activation.opencodeCertificates = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      if [ "$(${lib.getExe pkgs.opencode} service get env NODE_EXTRA_CA_CERTS)" != ${lib.escapeShellArg caBundle} ]; then
        run ${lib.getExe pkgs.opencode} service set env NODE_EXTRA_CA_CERTS ${lib.escapeShellArg caBundle}
      fi
    '';

    file = {
      ".config/opencode/opencode.jsonc".text = builtins.toJSON opencodeConfig;
      ".config/opencode/cache-hit.json".text = builtins.toJSON {
        currency = "USD";
        costUnit = "USD";
        display.panelBorder = false;
      };
      # OpenCode discovers TUI plugins as directories under its global config
      # directory, so this needs no `cli.json` entry. Symlinking the pinned
      # source tree keeps the entrypoint beside its `package.json` exports.
      ".config/opencode/plugins/opencode-rex-status".source = opencode-rex-status;
    };
  };
}
