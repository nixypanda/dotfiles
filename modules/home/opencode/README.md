# OpenCode

`default.nix` declares the settings and MCP servers. Terminal preferences are in
`modules/home/nu/env.nu`, and the pinned release is in `pkgs/opencode.nix`.

## MCP credentials

The shared OpenCode service doesn't inherit the shell environment, so save each
key with `opencode service set env <VAR> <key>`.

| Server | Credential |
| --- | --- |
| Playwright, co-installer | None; they run locally |
| Soulbeet | OAuth: sign in through `/mcps` as `soulbeet_admin` |
| CalCo | `CALCO_MCP_API_KEY`, created in CalCo's UI |
| Scryer | `SCRYER_MCP_API_KEY`, created under Settings → Profile → API keys |
| Home Assistant | `HOME_ASSISTANT_TOKEN`, the shared admin long-lived token |

The Home Assistant token is stored on the Mac:

```sh
opencode service set env HOME_ASSISTANT_TOKEN \
  "$(cat ~/Documents/tech/smart-home/home-assistant/private/ha-token.txt)"
```

## Gotchas

- After applying a change, run `/reload`, then check servers with `/mcps`.
  Reopen the TUI after a package update.
- `opencode mcp list` can report no servers outside a project even when the
  global config loaded.
- Agents sharing the Playwright connection also share browser state.
- OpenCode withholds its `done` and `error` status while it believes the
  terminal is focused, which depends on Rex sending a focus-out event.
