# Rivendell homelab runbook

This covers what the Nix modules can't: first-time setup, credentials, manual
settings, and recovery. Default ports are in `shared/ports.nix` as the
`homelab.services` option, Caddy's HTTPS access is in `infra/reverse-proxy.nix`,
and media and shared state paths are in `shared/paths.nix`. Other services keep
their state in `/var/lib/<service>`.

Glance, at <https://srt-n01-rivendell.tail7fbcc1.ts.net>, links to the services.
Home Assistant, Ferrofin, qBittorrent, and Prowlarr are also open on the LAN; the
other web apps are tailnet-only. Pi-hole still answers DNS on the LAN.

## Credentials

| Login | Where to find the password |
| --- | --- |
| qBittorrent: `qbittorrent_admin` | `sudo cat /run/agenix/qbittorrentPassword` |
| Scryer: `scryer_admin` (first login only) | `sudo cat /run/agenix/scryerAdminPassword` |
| Hedger and Paisa: `finance` | `sudo cat /var/lib/finance-auth/password` |
| Baby Buddy: `baby_buddy_admin` (first login only) | `sudo cat /var/lib/babybuddy/secrets/initial_admin_password` |
| Pi-hole | `sudo cat /run/agenix/piholeEnv` (the part after `=`) |
| Octo: the first admin | Vaultwarden |
| slskd web and API | Bitwarden |
| Prowlarr API key | `sudo nixarr list-api-keys` |

To rotate the finance password, replace the file and restart
`finance-auth.service`, then `caddy.service`. To rotate an agenix secret, see
[secrets/README.md](secrets/README.md). The qBittorrent password also needs a new
hash in `downloads/qbittorrent.nix`. Generate it with Python:

```python
import base64, hashlib, os
from getpass import getpass
salt = os.urandom(16)
dk = hashlib.pbkdf2_hmac("sha512", getpass().encode(), salt, 100000)
print(f"@ByteArray({base64.b64encode(salt).decode()}:{base64.b64encode(dk).decode()})")
```

## Media

- **Scryer:** the global quality profile is `4k` with the Balanced persona. Keep
  `One Pace` unmonitored, because pacekeeper owns that hardlinked tree.
- **pacekeeper:** it uses a Ferrofin API key. To rotate it, create a new key on
  Ferrofin's API keys page and re-encrypt `pacekeeper-jellyfin-api-key.age`.
- **Music:** Octo owns `/srv/media/library/octo`, filed as
  `Artist/Album/01 - Title`, and slskd shares it with Soulseek peers.
- **Disk use:** `media-unlinked [root] [min-size]` lists large files that have no
  hardlinks.

### Octo

On first setup, open <https://srt-n01-rivendell.tail7fbcc1.ts.net:9484/admin> and
create the admin account straight away, because the first visitor can claim it.

Octo fetches hearted songs from Soulseek, then YouTube. Hearted albums come from
Soulseek, then Lidarr. `octo-lidarr-setup.service` connects Lidarr to
qBittorrent and Octo's library, and Prowlarr sends it indexers.

Octo keeps a download only when it can prove that it is the right recording.
From 1 January 2027 that check needs a free AcoustID account, connected under
Soulseek → Verify downloads.

### Stremio Debrief

Install the addon once in Stremio, and the account syncs it to other devices. Get
its private manifest and dashboard URLs with
`sudo cat /var/lib/stremio-debrief/addon-url.txt`.

Incoming peers need port 4240 forwarded on the router. If a source URL contains
credentials, use the upstream module's `configFile` option with a private runtime
file; `settings.sources` ends up in the Nix store.

### BookOrbit

On first setup, open the tailnet URL and create the admin account with the token
from `sudo cat /var/lib/bookorbit/secrets/setup_bootstrap_token`.

Database migrations run on start. Downgrading needs a database backup from before
the upgrade.

## Home Assistant

On first setup, create the owner account and pair devices under Settings →
Devices & services. HTTP settings are under Settings → System → Network, not in
YAML.

For MCP access, enable Model Context Protocol under Settings → System → AI. The
endpoint needs an administrator account, and the tailnet URL must match Home
Assistant's configured internal or external URL. Client setup is in
[the OpenCode README](../modules/home/opencode/README.md).

## Finance

Run `sync-hledger` on the Mac to copy the tracked journals, prices, and the
Hedger and Paisa settings to `/srv/hledger` and refresh both apps. Edit those
files in the ledger repository, not on the server.

## StretchCo

On first setup, open the tailnet URL and create the admin account straight away,
because the first visitor can claim it.

The exercises, routines, and pictures aren't in Git. They live in `data/catalog`
in the StretchCo checkout on the Mac. Publish them from there, without sudo or a
restart:

```sh
just publish-catalog nixypanda@srt-n01-rivendell:/var/lib/stretchco-catalog
```

The server imports them on arrival. If they don't show up, check
`systemctl status stretchco-catalog-import`.

## Baby Buddy

On first setup, sign in as `baby_buddy_admin`, change the password, and add the
child and a user for each caregiver.

To pair an iPhone, install
[Baby Buddy Companion](https://apps.apple.com/app/id6788966667), then scan the QR
code under User → Add a device. Entries made while Tailscale is off sync later.

## Vaultwarden

The Bitwarden apps use it as a self-hosted server at
<https://srt-n01-rivendell.tail7fbcc1.ts.net:9483>. On first setup:

1. Set `SIGNUPS_ALLOWED = true` in `infra/vaultwarden.nix`, apply, and create your
   account in the web vault.
2. Set it back to `false`, apply, and check that signing up is refused.
3. Turn on two-step login and save the recovery code outside the vault.

Set the vault timeout action to **Lock** in every app. A locked app can still
open its offline copy when Rivendell is down; a logged-out one needs the server.

Every quarter, export the vault as password-protected JSON to iCloud Drive. Any
Bitwarden account can import it, but it leaves out attachments.

### Keep outside the vault

You may need these while the vault is unavailable, so keep them in Apple
Passwords:

- Vaultwarden URL, email, master password, two-step login secret, and recovery
  code
- restic password and vault export password
- Tailscale identity provider, primary email, and GitHub logins, with their
  recovery codes
- Rivendell's `nixypanda` password
- Mac login password and FileVault recovery key

Apple Passwords and the iCloud backup both need your Apple account. Keep its
login, your device passcodes, the Vaultwarden master password and recovery code,
and the restic password on paper too.

## Backups

CalCo, StretchCo, Baby Buddy, Vaultwarden, Home Assistant, BookOrbit, and Octo
are backed up to iCloud Drive with [restic](https://restic.net). **Nothing else
is**, including Lidarr, slskd, Scryer, Ferrofin, pacekeeper, media files, and
Home Assistant's sensor history.

1. `services/infra/backup.nix` runs each enabled service's `homelab.backups`
   entry to dump databases and copy files, then backs everything up to
   `/var/backup/restic` on Rivendell at 02:30.
2. `modules/home/homelab-backup` runs `copy-homelab-backups` on the Mac at login
   and every four hours from 10:00 to 22:00. It copies new snapshots to
   `Backups/rivendell` in iCloud Drive, and shows a notification when the newest
   snapshot is three days old.

Both keep the last two days, two past weeks, and two past months. The iCloud
repository prunes itself, so an emptied or reinstalled server cannot erase it.

The dashboard's Backups widget shows the age, size, and apps of the newest
snapshot on Rivendell, and turns red after 26 hours. Services declare their own
backups through `homelab.backups.<name>` (the options are in
`services/infra/backup.nix`); labels, paths, excludes, and database dumps all
come from that entry. The restore layout below is unchanged:
`var/lib/homelab-backup/<key>/<file>`. Disabled entries are skipped; if none are
enabled the restic job still runs and backs up the empty dump directory without
an app tag.

Both repositories use the password in `services/secrets/restic-password.age`.
Keep a copy outside Vaultwarden; without the password the backups, including the
vault's own, are unreadable.

### Restoring

From iCloud, on the Mac:

```sh
export RESTIC_PASSWORD_COMMAND="age --decrypt -i $HOME/.ssh/homelab-backup-key $HOME/.dotfiles/services/secrets/restic-password.age"
export RESTIC_REPOSITORY="$HOME/Library/Mobile Documents/com~apple~CloudDocs/Backups/rivendell"
restic snapshots
restic restore latest --target <empty directory>
```

On Rivendell, `sudo restic-homelab restore latest --target <directory>` does the
same from the local repository. Then stop the service and put the files back
with their original owner:

- **CalCo, StretchCo**: copy `var/lib/homelab-backup/<name>/<name>.db` to
  `/var/lib/<name>/`, and delete any `-wal` and `-shm` files there. For
  StretchCo, also copy `var/lib/stretchco-catalog` back into place.
- **Baby Buddy**: copy `var/lib/homelab-backup/babybuddy/db.sqlite3` and
  `var/lib/babybuddy/media` to `/var/lib/babybuddy/`.
- **Vaultwarden**: copy `var/lib/vaultwarden` back into place, then
  `var/lib/homelab-backup/vaultwarden/db.sqlite3` into it. Delete any
  `db.sqlite3-wal` and `db.sqlite3-shm` files there.
- **Home Assistant**: copy `srv/.state/home-assistant` back into place. It
  creates a new, empty history database when it starts.
- **BookOrbit**: load `var/lib/homelab-backup/bookorbit/bookorbit.pgdump` with
  `pg_restore --clean --if-exists -d bookorbit` as `postgres`, then copy back
  `srv/.state/bookorbit/data` and `var/lib/bookorbit/secrets`.
- **Octo**: stop Octo, copy `var/lib/homelab-backup/octo/library.db`,
  `accounts.db`, and `userdata.db` to `/srv/.state/octo/`, delete their
  `-wal` and `-shm` files, and copy any backed-up files beside them
  (`settings.json`, `accounts.key`, `family.key`, `acoustid-link.json`).
  Restore ownership to `octo:media` and key modes to `0600`.
