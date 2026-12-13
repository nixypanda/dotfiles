# OpenCode Home Manager module

`modules/home/opencode/` installs OpenCode from nixpkgs (version follows
`flake.lock`) and manages on `srt-l03-shire`:

- `~/.config/opencode/opencode.jsonc` — global settings: server
  `permissions` (mirrored into each tool-running agent), the cache-hit
  plugin, and the MCP servers below.
- `~/.config/opencode/cache-hit.json` — cache-hit display settings.
- `~/.config/opencode/plugins/opencode-rex-status` — pinned TUI plugin
  (see Rex below).

The settings load the local `plugins/no-rate-limit-retries/` server plugin
directly from its Nix store directory, so its entrypoint stays beside the
plugin directory even though Home Manager symlinks the config file. It
disables retries for HTTP 429 failures in all sessions, including
subagents; other failures keep OpenCode's retry policy. `cli.json` is not
managed by Home Manager; terminal preferences are overridden through
Nushell (see Rex below).

## Certificate trust

Home Manager sets `NODE_EXTRA_CA_CERTS` to the Nix-managed CA bundle for
shell-launched processes and persists it for OpenCode's shared service via
`opencode service set env`, so Claude agents trust the bundle even when
they bypass Claude's settings. Activation only updates the service when
the value differs.

## MCP servers

Servers are declared under `mcp.servers` in `default.nix` (URLs,
placeholders, and auth wiring live there). The shared service does not
inherit the shell environment, so persist keys with
`opencode service set env <VAR> <key>`. Check connections in the TUI with
`/mcps`; `opencode mcp list` can report no servers outside a project even
when the global config loaded.

- **Playwright** — headless, isolated profile; macOS uses the Nix-managed
  Chrome. Code Mode stays enabled; agents sharing one connection also
  share browser state, so coordinate browser actions within a project.

- **Soulbeet** — tailnet-only, OAuth. Sign in with `/mcps` on first use as
  `soulbeet_admin`; no API key or headers are stored in the config.

- **CalCo** — bearer key from `CALCO_MCP_API_KEY` (`{env:...}` placeholder);
  create a read or read_write key in CalCo's UI, never in the Nix config.
  If unset, OpenCode sends an empty bearer value and CalCo answers `401`;
  other servers are unaffected.

- **Scryer** — bearer key from `SCRYER_MCP_API_KEY`; create it under
  Settings → Profile → API keys (keys start with `ska`).

- **Home Assistant** — token auth instead of OAuth (the OAuth page always
  requires interactive login). Supply the shared admin long-lived token
  through `HOME_ASSISTANT_TOKEN`:

  ```sh
  opencode service set env HOME_ASSISTANT_TOKEN \
    "$(cat ~/Documents/tech/smart-home/home-assistant/private/ha-token.txt)"
  ```

  The tailnet URL must match Home Assistant's configured internal or
  external URL. To prefer OAuth, remove the `oauth`/`headers` fields in
  `default.nix` and sign in with `/mcps`.

## Rex and terminal status

OpenCode reports working/waiting/idle natively via OSC 7501, but never
`done` or `error`, so the pinned
[opencode-rex-status](https://github.com/martinmiglio/opencode-rex-status)
TUI plugin fills that gap: a session that finishes or fails in a
background tab stays flagged until focused. It only runs when
`REX_SESSION` is set and requires OpenCode 2.2+. Pinned as the
`opencode-rex-status` flake input; Home Manager symlinks the whole tree
so `rex-status.mjs` stays beside the `package.json` exporting `./tui`
(`cli.json` needs no `plugins` entry). Watch for a `rex.status` setup
entry in `~/.local/share/opencode/log/opencode.log`, or run the upstream
tests with `node --test` in the plugin directory.

`modules/home/nu/env.nu` sets `OPENCODE_CLI_CONFIG_CONTENT` to disable
session tabs (`tabs.mode = "off"`) and all attention sounds/notifications;
Rex handles alerts via the native OSC 7501 reports.

## Update and apply

```sh
nix flake update nixpkgs            # OpenCode (or opencode-rex-status)
just build-home shire && just apply-home shire
```

Use `/reload` to force a config reload, then `/mcps` to check servers.
Reopen the TUI when switching to a new CLI package.
