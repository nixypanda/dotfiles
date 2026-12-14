# `dotfiles`

Nix flake-based dotfiles for my Mac and home server.

## Current setup

| Host              | Flake output                     |
| ----------------- | -------------------------------- |
| `srt-l03-shire`   | `darwinConfigurations` + `homeConfigurations` |
| `srt-n01-rivendell` | `nixosConfigurations` (Home Manager integrated) |

User config is Home Manager on both; the server login shell is Bash with
Nushell installed for interactive use. Layout and import direction are
described in [AGENTS.md](AGENTS.md#entrypoints-and-layout); home server
services in [services/README.md](services/README.md).

## Services

Rivendell runs a self-hosted homelab stack declared under `services/`;
operational details, state paths, and service wiring live in
[services/README.md](services/README.md).

| Service | What it does | Repo |
| --- | --- | --- |
| CalCo | Calorie and macro tracker with web/iOS frontends and MCP tools ([module](services/calco.nix)) | [nixypanda/calco](https://github.com/nixypanda/calco) |
| Hedger | Read-only hledger web dashboard ([module](services/hledger.nix)) | [nixypanda/hedger](https://github.com/nixypanda/hedger) |
| Stremio Debrief | Local Stremio addon that downloads and streams torrents over HTTP ([module](services/stremio-debrief.nix)) | [nixypanda/stremio-debrief](https://github.com/nixypanda/stremio-debrief) |
| pacekeeper | Watches One Pace releases and manages the library | [services/pacekeeper/](services/pacekeeper/) |

The server also runs Home Assistant, Pi-hole, Glance, Prowlarr, qBittorrent,
Ferrofin, Scryer, BookOrbit, Navidrome, Soulbeet, slskd, Paisa, and rex.

## Setup

These commands assume the repo lives at `~/.dotfiles`. Operational commands
are justfile recipes (`<verb>-<object> [host]`); run `just` to list them.
The host argument accepts a canonical name or a short alias (`shire`,
`rivendell`) from the flake's `hostRegistry`, and defaults to this machine.

Apply everything for this machine:

```sh
cd ~/.dotfiles
just apply          # add a host alias to override, e.g. `just apply shire`
```

On the Mac, `just apply rivendell` evaluates the flake locally, builds on
Rivendell over Tailscale, and activates there; on Rivendell it switches
locally. Use `just apply-home` / `just apply-system` for a single layer.

### Adding a machine

Add an entry to `hostRegistry` in `flake.nix` (`platform`, `system`, `user`,
`aliases`), then add `configuration.nix` and `home.nix` under
`hosts/<host-name>/` — both constructors require these files. Outputs and
just recipes pick the host up automatically.

### Updating inputs

`just update-flake` updates `flake.lock`, then refreshes custom package
versions and hashes with `nix-update` from the locked nixpkgs.
`just update-packages` retries the package step alone. Linux-only
applications still need building on Rivendell. Updates stop at the first
failure and can leave partial changes: review the diff and run the relevant
builds before applying.

### Validation

See [Tests / Validation](AGENTS.md#tests--validation) for evaluation and
build checks.

### Caveat

Rivendell homelab secrets under `services/secrets/` are encrypted with
[agenix](https://github.com/ryantm/agenix). If you plan to use these
dotfiles, replace those files with your own secrets or remove the
references from the codebase.
