# Repository guidance for coding agents

Nix flake-based dotfiles for macOS (nix-darwin and Home Manager) and a NixOS
home server. Commands assume the repository lives at `~/.dotfiles`.

## Entrypoints and layout

- `flake.nix`: inputs, host registry, and configuration outputs.
- `justfile`: operational commands; run `just` to list recipes.
- `Readme.md`: setup overview; `services/README.md`: homelab runbook.
- `pkgs/`: custom derivations, repacked binaries, and fork overlays.
- `colorschemes/`: authored data using `builtins` only.
- `modules/home/`: reusable user/program configuration.
- `modules/system/{darwin,nixos}/`: reusable system configuration.
- `services/<domain>/`: reusable NixOS service modules, imported by
  `services/default.nix`; `services/shared/` holds ports, paths, and policy.
- `hosts/<host>/`: machine identity, hardware, and host-only overrides.

Imports flow from hosts toward reusable configuration and packages:

```text
hosts → services → modules → pkgs / colorschemes
```

Hosts may also import modules directly. `pkgs/` and `colorschemes/` never import
higher layers; modules never import services or hosts; services never import
hosts; hosts never import each other. Enforce with `just check-layout`.
Keep a module's helpers beside it; use a folder with `default.nix` for
multi-file modules.

## Build and apply

Host arguments accept canonical names or aliases from `hostRegistry`:
`srt-l03-shire` / `shire` (Darwin), `srt-n01-rivendell` / `rivendell` (NixOS).
Omitting the host uses the current hostname. Run `just` to list all recipes.

`just apply rivendell` and `just build rivendell` build on the server over
Tailscale when run from the Mac, and operate locally on Rivendell. Local
`aarch64-darwin` cannot build Linux-only derivations. Remote commands use
`~/.ssh/rivendell-ssh-key`; activation prompts for sudo.

### Server constraints

- SSH: `ssh nixypanda@srt-n01-rivendell` over Tailscale.
- Keep XFCE/LightDM available for local recovery.
- Keep the server login shell as Bash; Nushell as a login shell breaks ordinary
  SSH remote commands.
- Keep Linux-only `usbutils` and `usb-modeswitch` in `modules/home/cli.nix`
  guarded with `lib.optionals stdenv.hostPlatform.isLinux`.

### Removing flake inputs

Remove the input, its `outputs` argument, and referencing overlays/modules, then
run `nix flake lock`. Search for leftovers with
`rg -n -i "<name>|<name variants>" .`.

## Tests / Validation

This repository uses Nix evaluation/builds and targeted linting rather than a
conventional unit-test suite. For small changes, evaluate the affected output:

```sh
nix eval --raw .#homeConfigurations.srt-l03-shire.activationPackage.drvPath
nix eval --raw .#darwinConfigurations.srt-l03-shire.system.drvPath
nix eval --raw .#nixosConfigurations.srt-n01-rivendell.config.system.build.toplevel.drvPath
```

Rerun failures with `--show-trace`. Use `just build-home shire`,
`just build-system shire`, or `just build-system rivendell` when a build is
needed. For direct validation builds, use `nix build --no-link` to avoid
changing the `result` symlink.

Allow 120 seconds for evaluation, 600 seconds for builds, or 1200 seconds after
large input updates. Nix needs access to `~/.cache/nix` and the store; resolve
sandbox/cache access errors through the harness rather than changing project files.

### Formatting and linting

Run checks on changed files. For Lua changes, also open Neovim to check it loads.

| Files | Commands |
| --- | --- |
| Nix | `nixfmt <file>`, `statix check <file>`, `deadnix --fail <file>` |
| Lua | `stylua <file>`; config: `modules/home/nvim/lua/stylua.toml` |
| Shell | `shellcheck <script.sh>`; optional formatting: `shfmt -w <script.sh>` |
| Markdown | `rumdl check <file>`, `vale <file>` |

Markdown tool configuration lives in `modules/home/rumdl/rumdl.toml` and
`modules/home/vale/vale.ini`.

## Editing conventions

- Keep diffs focused and follow surrounding module patterns.
- Avoid editing or committing secrets, including agenix `.age` files under
  `services/secrets/`, tokens, and credentials.
- In Nix, group repeated attribute prefixes; prefer `inherit (expr) attr;` and
  `_:` for unused arguments where appropriate.
- Keep `...` in flake `outputs` patterns when omitting arguments such as `self`;
  otherwise evaluation can fail with an unexpected-argument error.
- Check generated shell semantics after formatting Nix strings with heredocs.
  When moving builder code into another language, read variables such as `$out`
  from the environment (for example, `os.environ["out"]`).
- Prefer `#!/bin/sh` with `set -eu`; use Bash with `set -euo pipefail` when needed.
- Nushell configuration lives in `modules/home/nu/` and is concatenated into
  `programs.nushell.extraConfig`; avoid non-Nix runtime dependencies.

## Neovim

Plugin declarations and wiring live in `modules/home/nvim/default.nix`; focused
Lua configs live in `modules/home/nvim/lua/`.

- Add plugin configs through the existing `plug(...)` / `lazy_plug(...)` helpers.
- Follow immediate `require("plugin").setup(...)` or lazy
  `require("lz.n").load({ ... after = function() ... end })` patterns nearby.
- Use `vim.keymap.set` with `desc`; keep leader mappings under existing groups
  such as `<leader>g` and `<leader>l`.

Formatter and linter wiring is maintained in `lua/conform.lua` and `lua/lint.lua`
under the Neovim module.
