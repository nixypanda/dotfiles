{
  lib,
  pkgs,
  opencode-rex-status,
  ...
}:
let
  caBundle = "/etc/ssl/certs/ca-certificates.crt";

  # Paths outside the active project prompt for approval by default (the
  # `external_directory` base policy asks). Allow /tmp read+write and
  # /nix/store read-only. Global `permissions` are inherited by every agent,
  # but shipped agents append their own rules after them, so mirror the same
  # set into each tool-running agent. `title` and `summary` deny all actions
  # and never touch the filesystem, so they are left alone.
  permissions = [
    # macOS /tmp is a symlink to /private/tmp; explicit paths are canonicalized
    # before matching, so cover both spellings.
    {
      action = "external_directory";
      resource = "/tmp/*";
      effect = "allow";
    }
    {
      action = "external_directory";
      resource = "/private/tmp/*";
      effect = "allow";
    }
    {
      action = "read";
      resource = "/tmp/*";
      effect = "allow";
    }
    {
      action = "edit";
      resource = "/tmp/*";
      effect = "allow";
    }
    {
      action = "read";
      resource = "/private/tmp/*";
      effect = "allow";
    }
    {
      action = "edit";
      resource = "/private/tmp/*";
      effect = "allow";
    }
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
    mcp.servers.playwright = {
      type = "local";
      command = [
        (pkgs.lib.getExe pkgs.playwright-mcp)
        "--headless"
        "--isolated"
      ]
      ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isDarwin [
        "--browser"
        "chrome"
        "--executable-path"
        "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
      ];
    };
    agents = {
      build.permissions = permissions;
      plan.permissions = permissions;
      general.permissions = permissions;
      explore.permissions = permissions;
    };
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
