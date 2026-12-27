# `dotfiles`

Nix flake-based dotfiles for my Mac and home server.

| Host | Flake output |
| --- | --- |
| `srt-l03-shire` | `darwinConfigurations` + `homeConfigurations` |
| `srt-n01-rivendell` | `nixosConfigurations` (Home Manager integrated) |

Repository layout and conventions are in [AGENTS.md](AGENTS.md#entrypoints-and-layout).

## Services

Rivendell runs a self-hosted stack declared under `services/`. The runbook is
[services/README.md](services/README.md). My own projects:

| Service | What it does |
| --- | --- |
| [CalCo](https://github.com/nixypanda/calco) | Calorie and macro tracker with web/iOS frontends and MCP tools |
| [Hedger](https://github.com/nixypanda/hedger) | Read-only hledger web dashboard |
| [Stremio Debrief](https://github.com/nixypanda/stremio-debrief) | Stremio addon that downloads and streams torrents over HTTP |
| pacekeeper (private) | Watches One Pace releases and manages the library |
| StretchCo (private) | Stretching and flexibility tracker with guided routines |

It also runs Home Assistant, Pi-hole, Glance, Prowlarr, qBittorrent, Ferrofin,
Scryer, BookOrbit, Octo, Lidarr, slskd, Paisa, Baby Buddy, and rex.

## Usage

The repository must live at `~/.dotfiles`. Run `just` to list all commands.

```sh
just apply              # this machine
just apply rivendell    # from the Mac: builds and activates on the server
```

### Adding a machine

Add an entry to `hostRegistry` in `flake.nix`, then add `configuration.nix` and
`home.nix` under `hosts/<host-name>/`. Outputs and recipes pick it up
automatically.

### Updating

`just update-flake` updates `flake.lock`, then runs `just update-packages` for
`aac`, `ferrofin`, `hledger-lsp`, `nowplaying-cli`, `opencode`, and `scryer`.
Update `claude-code` and `octo` by hand in `pkgs/`. Updates stop at the first
failure and can leave partial changes, so review the diff and
[validate](AGENTS.md#tests--validation) before applying.

### Reusing this repository

Secrets under `services/secrets/` are encrypted with
[agenix](https://github.com/ryantm/agenix) for my machines. Replace them with
your own or remove the references.
