# Homelab Secrets

This directory stores agenix-encrypted secret files for the Rivendell homelab.

Rivendell recipient:

```text
ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKyBYbJ6EtAqs6yI3LPtfcCLQdkhK2VM+ezj0Vfiz/fy root@srt-n01-rivendell
```

The NixOS config uses `/etc/ssh/ssh_host_ed25519_key` as its decryption
identity on the server. Encrypt every secret in this directory to the
Rivendell recipient above.

Current secrets:

- `calco.env.age`: wired as `age.secrets.calcoEnv` for the CalCo service.
- `calco-opencode-api-key.age`: wired as `age.secrets.calcoOpencodeApiKey`
  for the CalCo assistant's OpenCode Go API key.
- `onepacerr-jellyfin-password.age`: wired as
  `age.secrets.onepacerrJellyfinPassword` for the dedicated `onepacerr`
  Ferrofin (Jellyfin-compatible) service account.
- `qbittorrent-password.age`: wired as `age.secrets.qbittorrentPassword` and
  owned by `root:arr-secrets` with mode `0440`. The group has no login members,
  so read it with `sudo cat /run/agenix/qbittorrentPassword` when configuring
  Scryer's qBittorrent download client.
- `scryer-admin-password.age`: wired as `age.secrets.scryerAdminPassword` for
  Scryer's temporary bootstrap password for the `scryer_admin` user. It only
  seeds a new database, but the credential must remain configured on every
  start because `LoadCredential` is unconditional.
- `slskd.env.age`: wired as `age.secrets.slskdEnv` (`EnvironmentFile`) for
  slskd, enabled at the Soulbeet cutover (Change B). The
  `SLSKD_SLSK_USERNAME`/`SLSKD_SLSK_PASSWORD` values are the real Soulseek
  account credentials, encrypted (values never in the repo; no
  `TODO-REPLACE-ME` placeholders). The generated web UI and API credentials
  are backed up in the gitignored `passes/slskd-web` and
  `passes/slskd-api-key` files.
- `soulbeet.env.age`: wired as `age.secrets.soulbeetEnv` (`EnvironmentFile`)
  for Soulbeet; contains the `SLSKD_API_KEY` matching slskd's.
