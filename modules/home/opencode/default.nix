{
  lib,
  pkgs,
  co-installer,
  ...
}:
let
  common = import ../ai-common.nix { inherit lib pkgs; };

  inherit (common) caBundle;

  # Paths are canonicalized before matching, and macOS /tmp links to /private/tmp, so
  # cover both.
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

  # Shipped agents append their own rules after the global ones, so mirror these into
  # each tool-running agent. `title` and `summary` deny everything already.
  permissions = tmpRules ++ [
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
      co-installer = {
        type = "local";
        command = [
          (lib.getExe co-installer.packages.${pkgs.stdenv.hostPlatform.system}.default)
          "mcp"
        ];
      };
      higgsfield = {
        type = "remote";
        url = "https://mcp.higgsfield.ai/mcp";
      };
      # Create the API key in CalCo's UI (read or read_write scope).
      calco = {
        type = "remote";
        url = "https://srt-n01-rivendell.tail7fbcc1.ts.net:9464/api/mcp";
        oauth = false;
        headers.Authorization = "Bearer {env:CALCO_MCP_API_KEY}";
      };
      # Create the API key under Settings -> Profile -> API keys.
      scryer = {
        type = "remote";
        url = "https://srt-n01-rivendell.tail7fbcc1.ts.net:9471/mcp";
        oauth = false;
        headers.Authorization = "Bearer {env:SCRYER_MCP_API_KEY}";
      };
      # Enable the integration under Settings -> System -> AI first. The token is the
      # shared admin token from private/ha-token.txt.
      home-assistant = {
        type = "remote";
        url = "https://srt-n01-rivendell.tail7fbcc1.ts.net:9477/api/mcp";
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
    # Claude Code reports no release dates or families, so OpenCode cannot collapse
    # older generations.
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

    # The shared service does not inherit the shell environment.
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
    };
  };
}
