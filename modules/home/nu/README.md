# Nushell Home Manager module

`modules/home/nu/` is concatenated into `programs.nushell.extraConfig` (and
`extraEnv` for `env.nu`) by `default.nix`.

Program status (OSC 7501) comes from the external `nu-program-status` repo,
pinned as a non-flake input (`nu-program-status` in `flake.nix`); runtime
files load from the Nix store. Hook semantics, upstream tests, and the
vendored-file note live in that repo:
<https://github.com/nixypanda/nu-program-status>

Update only that input with:

```sh
nix flake update nu-program-status
```
