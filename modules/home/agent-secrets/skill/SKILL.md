---
name: agent-secrets
description: Use a password, API key or token from the user's Bitwarden vault without seeing its value. Read this before any command that needs a credential, and before asking the user to paste one or looking for one in a file.
---

# Agent secrets

`aac run` asks the user to approve one vault item, then passes it to a single
command as an environment variable:

```sh
aac run --id sonarr --env SONARR_API_KEY=password -- ./check-sonarr.sh
```

Fields for `--env VAR=field`: `username`, `password`, `uri`, `notes`, `totp`.

`--id` also accepts an item name, because `aac` hands it to Bitwarden's search.
Work out the likely name from the service, such as `sonarr`, and try it. Don't
ask the user for an ID first.

## Rules

- Use only `aac run`. Never use `aac connect`, or `aac --id` or `aac --domain`
  without `run`: they print the credential into your context.
- Never run `bw`, `aac listen` or `aac connections clear`. Those are the user's.
- Never print, log or save the value. That rules out `env`, `printenv`, `echo`,
  `set -x` and verbose HTTP output such as `curl -v`.
- Map only the fields the command needs. Don't use `--env-all`.
- Don't read plaintext credential files, such as `passes/` in the dotfiles
  repository, unless the user asks you to.
- Say which item you need and what the command does before you run it. The
  approval prompt shows the item, not the command.

## Expanding the variable

The variable exists only inside the child process, so your own shell must not
expand it. Use single quotes, and keep the value out of command arguments, which
other processes can see:

```sh
aac run --id <item-name> --env API_KEY=password -- \
  sh -c 'printf "X-Api-Key: %s\n" "$API_KEY" | curl -fsS -H @- http://host/api'
```

`aac` writes its own log lines to stdout. If you need clean output, redirect it
to a file inside the child command instead of piping `aac run` into a parser.

## When it fails

The request waits up to 120 seconds for approval. Read the error message rather
than the exit code: a denied request and a missing item both exit with 4.

- **Denied:** stop and ask. Don't retry or look for the credential elsewhere.
- **Timed out or can't connect:** ask the user to check that `aac listen` is
  running and unlocked in their own terminal.
- **No saved connection:** ask the user to pair from their own terminal. Don't
  ask for the pairing token in chat.
- **Not found:** the name may match no item or several. Ask the user for the
  exact name or the item ID. Only Bitwarden items of type Login work.
- **Several saved connections:** run `aac connections list`, then pass
  `--session <fingerprint>`.
