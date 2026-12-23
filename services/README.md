# Rivendell Homelab

This host keeps the service shape declarative and leaves app-owned setup state
inside each application's state directory.

## Paths

The canonical media and state paths are defined in `services/paths.nix`.
`services/default.nix` passes it to every service module as the `paths`
argument; no copies are written under `/etc/homelab`.

Run `media-unlinked` on Rivendell to list files larger than 50 MiB under
`/srv/media` whose hardlink count is one. It accepts optional root and minimum
size arguments, for example `media-unlinked /srv/media/library 100M`.

## Services

`homelab.nix` defines every service's local/tailnet ports and the tailnet
host — this file does not duplicate them. Glance publishes the service
links; `reverse-proxy.nix` configures Caddy's tailnet HTTPS access. The
localhost listeners are not opened in the firewall. Home Assistant also
allows direct LAN access for onboarding and device control.

## Soulbeet + Navidrome + slskd

Native services (no containers): Navidrome serves music/Subsonic,
Soulbeet provides discovery/downloads/library management, and slskd is
the Soulseek client — URLs and ports come from `homelab.nix`. State lives
in `/srv/.state/navidrome` and `/srv/.state/soulbeet` (slskd's fixed
`/var/lib/slskd` app directory is the exception); slskd downloads land in
`/srv/media/downloads/soulbeet`. Navidrome's library is
`/srv/media/library/music/_default` (stays empty, `0700` navidrome-owned);
Soulbeet files per-user libraries under `/srv/media/library/music/<username>`,
hardlinked from the existing music trees.

Keep slskd's web bind loopback-only (`settings.web.ip_address =
"127.0.0.1"`; slskd 0.26.2 otherwise defaults to `[::]`). slskd shares
the whole music library for uploads
(`shares.directories = paths.library.music`), so Soulseek peers can fetch
any file under `/srv/media/library/music`.

Accounts: the pre-existing Navidrome database holds `navidrome_admin`
(password in Bitwarden; reset with `navidrome-cli user edit` if
needed) and the linked `soulbeet_admin` account with the same password
(original Soulbeet local password in Bitwarden). Only
`SLSKD_API_KEY` comes via Soulbeet's `EnvironmentFile`
(`soulbeet.env.age`), matching slskd's `slskd.env.age`; `SLSKD_URL` is
systemd environment in `soulbeet.nix`. The MCP endpoint is enabled
(`MCP=on` in `soulbeet.nix`), tailnet-only via Caddy.

Back up `/srv/.state/navidrome` (e.g. `navidrome-cli backup create`),
`/srv/.state/soulbeet` (including `secret.key` — losing it signs everyone
out and makes stored Navidrome passwords unreadable), and
`/var/lib/slskd`. The former SoulSync data dirs (`/srv/.state/soulsync`,
`/srv/media/downloads/soulsync`, `/srv/media/library/music-soulsync`) are
kept on disk as unmanaged backup; the state dir is root-only now that the
`soulsync` user is gone.

## Home Assistant

The native NixOS service is reachable on LAN port 8123 and at
<https://srt-n01-rivendell.taila65e7f.ts.net:9477> over the tailnet. On first
setup, create the owner account and pair devices under Settings → Devices & services.

`home-assistant.nix` manages the base configuration and packages Philips CoAP,
LocalTuya, and SmartIR. HTTP settings are maintained in Settings → System →
Network, not YAML. Accounts, device registries, dashboards, and UI-managed
automations, scripts, and scenes persist in `/srv/.state/home-assistant`;
the writable YAML includes are initialized only when absent. Back up this
directory to preserve onboarding and device configuration.

The module includes the `mcp_server` component; enable the Model Context
Protocol integration once under Settings → System → AI → Model Context
Protocol (no YAML setup). The `/api/mcp` endpoint requires an administrator
account and accepts OAuth or a long-lived access token as a Bearer header.
The tailnet URL must match Home Assistant's configured internal or
external URL. Client-side setup lives in
`modules/home/opencode/README.md`.

## Stremio Debrief

`stremio-debrief` runs a Stremio addon that downloads Torrentio torrents on
Rivendell with its embedded native (librqbit) backend. Downloads continue to
completion after the player closes, and later plays reuse the on-disk cache.
Clients play the cached HTTP stream over the tailnet.

- Addon manifest: `https://srt-n01-rivendell.taila65e7f.ts.net:9479/<token>/manifest.json`
- Status dashboard: `https://srt-n01-rivendell.taila65e7f.ts.net:9479/<token>/`
- It generates the token and both URLs on first start. Read them with
  `sudo cat /var/lib/stremio-debrief/addon-url.txt`.
- Glance links to the status dashboard through a runtime-generated
  environment file, so the token never enters the Nix store or the repo.
- Cache: `/srv/media/cache/stremio-debrief` (200 GiB budget, 10 GiB free-space
  reserve).
- Torrentio defaults to `https://torrentio.strem.fun/manifest.json`. Replace
  `settings.sources` in `services/stremio-debrief.nix` for public provider or
  filter settings. For credential-bearing URLs, use the upstream module's
  `configFile` option with a private runtime JSON file, never a Nix store path.
- Install the addon once in Stremio; the account syncs it to the other devices.
- Local configuration adds the Glance environment-file adapter and
  Rivendell's media-mount safeguards to the upstream module.
- The native backend listens on peer port 4240 (TCP and UDP, for DHT). The
  firewall allows it; router forwarding for 4240 is still required for
  incoming peers and lives outside Nix.

## BookOrbit

Native NixOS service (no containers), using the BookOrbit package from the locked
nixpkgs input; state is in `/srv/.state/bookorbit`, PostgreSQL uses the native
`postgresql_16` service with pgvector. The app listens on `127.0.0.1:3000` and
is exposed at `https://srt-n01-rivendell.taila65e7f.ts.net:9478`.

Books and audiobooks are writable at `/books/books` and `/books/audiobooks`
so downloaded requests can be filed, including audio added to existing ebooks.
Manga remains read-only at `/books/manga`.
The Library Dock is `/srv/media/.bookorbit` at `/books/dock`.
BookOrbit manages creation of the shared books, manga, and audiobook directories.
The audiobook directory is owned by `bookorbit:media`; books and manga remain
owned by `nixypanda:media`. The audiobook download directory at
`/srv/media/downloads/audiobooks` is retained with `nixypanda:media` ownership.
These directory rules do not recursively change existing file ownership.

Separate bind mounts currently prevent hardlinks from downloads into the Dock,
so imports fall back to copying and consume additional disk space until the
common-mount hardlink migration is implemented.

Secrets (`jwt_secret`, `setup_bootstrap_token`) are generated at runtime under
`/var/lib/bookorbit/secrets` and are not in the Nix store. PostgreSQL uses a
local peer-authenticated `bookorbit` role/database with pgvector.

First setup: apply with `just apply-system rivendell`, wait for
`bookorbit.service`, then open the tailnet URL and create the admin account
using `sudo cat /var/lib/bookorbit/secrets/setup_bootstrap_token`.

Migration/rollback: update or roll back the nixpkgs input and service
config, then apply. Database migrations run through `bookorbit-migrate`
before the server starts. Downgrades require a pre-upgrade database
backup and restore.

## Hedger

Hedger uses a single server on port 9450. It serves all three journals under
`/srv/hledger/journals` as separate ledgers (Mine, Wife, Combined) selectable
in the app. Caddy terminates Tailscale TLS on port 9450 and proxies to Hedger's
module-managed nginx listener on `127.0.0.1:8083`, which serves the shared
frontend and proxies `/api/*` to the single localhost-only Hedger backend on
port 5001.

Caddy requires HTTP Basic Auth for both Hedger (9450) and Paisa (9460), including
their API routes. Both use the `finance` username and the same randomly generated
password. Retrieve it on Rivendell with `sudo cat /var/lib/finance-auth/password`.
The password is created on first deployment and retained across rebuilds; only
its hash is readable by Caddy. The login is in addition to tailnet access. Back
up `/var/lib/finance-auth/password` if you need to preserve the credential when
reinstalling the server. To rotate it, replace that file with a new random
password and restart `finance-auth.service` followed by `caddy.service`.
Hedger's service worker would otherwise intercept the browser's login challenge,
so Caddy serves a non-intercepting worker for Hedger. Existing visitors may need
to clear Hedger's site data once (including its service worker) and reload to
get the browser login prompt. This disables Hedger's offline app-shell cache.

Journal paths are supplied by the NixOS module. Per-ledger display and
investment settings live in version-1 settings files under
`/srv/hledger/hedger/` (`hedger-mine.yaml`, `hedger-wife.yaml`,
`hedger-combined.yaml`), which are synced from the tracked ledger source.
Hedger loads each journal into an immutable snapshot at startup. Home Manager
installs `sync-hledger` as a normal command available anywhere on the Mac; it
reloads `hedger-mine` after synchronizing journals or prices.

## CalCo

`MCP_ALLOWED_HOSTS` is set to the CalCo vhost's tailnet authority (plus
loopback) in `services/calco.nix` because CalCo's MCP endpoint rejects `Host`
headers not on its allowlist and Caddy preserves the incoming `Host`.

## StretchCo

State is a single SQLite file, `/var/lib/stretchco/stretchco.db`.
`stretchco-migrate` creates and migrates it before the backend starts. A daily
timer writes verified `.db.zst` backups to `/var/backup/stretchco` and prunes
them after 14 days; the plain `.db` files from before 2026-12-22 are left alone.
On first setup, open the tailnet URL and create the admin account straight away,
because the first visitor can claim it. The admin uses the app like any other
user and can also create accounts from the admin page.

## Declarative State

Nix declares the services through [nixarr](https://nixarr.com), native
NixOS modules, and separate application modules: ports/firewall, Caddy
access, Glance links, media users/groups, state directories, and each
service's configuration and secrets wiring. Application accounts, pairing,
and first-run database state are configured through each service's section
above or its live UI. All state paths are listed in `paths.nix` (Hedger
paths above). Back up state after setup and before upgrades; state backups
do not include media libraries such as `/srv/media/library/audiobooks` —
back up media separately.

## iCloud backups

CalCo, StretchCo, Home Assistant and BookOrbit are backed up to iCloud Drive
with [restic](https://restic.net). Other services, media files, and Home
Assistant's sensor history are not.

1. `services/backup.nix` dumps the databases and backs everything up to
   `/var/backup/restic` on Rivendell at 02:30.
2. `modules/home/homelab-backup` runs `copy-homelab-backups` on the Mac at login
   and every four hours from 10:00 to 22:00. It copies new snapshots to a
   separate repository, `Backups/rivendell` in iCloud Drive, and shows a
   notification when the newest snapshot is three days old.

Both keep the last two days, two past weeks, and two past months. The iCloud
repository prunes itself, so an emptied or reinstalled server cannot erase it.

Both repositories use the password in `services/secrets/restic-password.age`,
encrypted for Rivendell and for the Mac's `~/.ssh/github-key`. Keep a copy in
Bitwarden; without the password the backups are unreadable.

To restore from iCloud on the Mac:

```sh
export RESTIC_PASSWORD_COMMAND="age --decrypt -i $HOME/.ssh/github-key $HOME/.dotfiles/services/secrets/restic-password.age"
export RESTIC_REPOSITORY="$HOME/Library/Mobile Documents/com~apple~CloudDocs/Backups/rivendell"
restic snapshots
restic restore latest --target <empty directory>
```

On Rivendell, `sudo restic-homelab restore latest --target <directory>` does the
same from the local repository. Then stop the service and put the files back
with their original owner:

- **CalCo, StretchCo**: copy `var/lib/homelab-backup/<name>/<name>.db` to
  `/var/lib/<name>/`, and delete any `-wal` and `-shm` files there.
- **Home Assistant**: copy `srv/.state/home-assistant` back into place. It
  creates a new, empty history database when it starts.
- **BookOrbit**: load `var/lib/homelab-backup/bookorbit/bookorbit.pgdump` with
  `pg_restore --clean --if-exists -d bookorbit` as `postgres`, then copy back
  `srv/.state/bookorbit/data` and `var/lib/bookorbit/secrets`.

## Media stack

Ferrofin and Scryer replace Jellyfin, Sonarr, Radarr, Bazarr, Seerr, and
Recyclarr; qBittorrent and Prowlarr remain. Service wiring (paths, ports,
connected clients) lives in `services/media/`; what is not in code:

- Ferrofin serves the adopted Jellyfin database in place
  (`/srv/.state/ferrofin`), including on LAN clients; the upstream
  `jellyfin-web`/`jellyfin-ffmpeg` packages are its frontend/transcode
  dependencies, not a Jellyfin server.
- Scryer's administrator is `scryer_admin` (reserved `admin` disabled);
  the global quality profile is `4k` with the Balanced persona. Keep
  `One Pace` unmonitored because pacekeeper owns that hardlinked tree.
  The MCP endpoint is pinned on (`SCRYER_MCP_ENABLED`, see
  `services/media/scryer.nix`); clients use a `ska…` API key.
- Pre-cutover backups remain in `/srv/.state/cutover-backups`; remove them
  after the soak period.

## Secrets

The qBittorrent Web UI password is encrypted with agenix and decrypted at
runtime to `/run/agenix/qbittorrentPassword`. Read it with
`sudo cat /run/agenix/qbittorrentPassword` when adding qBittorrent as
Scryer's download client; the username is `qbittorrent_admin`. (Why
`sudo`, and how to regenerate the PBKDF2 hash in `Password_PBKDF2`, are
commented beside the declarations in `services/media/default.nix`.)

The Scryer bootstrap administrator is `scryer_admin`, password decrypted
to `/run/agenix/scryerAdminPassword`; the reserved `admin` account is
disabled and does not accept logins. Why the secret must stay configured
after first login is commented in `services/media/scryer.nix`.

### pacekeeper

pacekeeper runs as a native systemd service and owns the One Pace tree. It
monitors One Pace releases, queues missing or updated episodes in qBittorrent,
and hard-links completed downloads into the Ferrofin (Jellyfin-compatible)
shows library. It listens on `127.0.0.1:3011` and is exposed at
<https://srt-n01-rivendell.taila65e7f.ts.net:9470>. It reuses
`qbittorrentPassword` and the Ferrofin API key encrypted as
`pacekeeper-jellyfin-api-key.age`
(`/run/agenix/pacekeeperJellyfinApiKey`); rotate the key in Ferrofin's
API keys page and re-encrypt the file to rotate it. Both secrets are decrypted
by agenix under `/run/agenix/` and passed via systemd `LoadCredential`;
neither is copied into the Nix store.

Prowlarr API keys are managed internally by nixarr. Use
`sudo nixarr list-api-keys` on the server to view them.
