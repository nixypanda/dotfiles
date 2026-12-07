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

`homelab.nix` defines service ports and the tailnet host. Homepage publishes the
service links; `reverse-proxy.nix` configures Caddy's tailnet HTTPS access.
Selected endpoints at `https://srt-n01-rivendell.taila65e7f.ts.net:<port>`:

| Service | HTTPS port | Application listener |
| --- | --- | --- |
| Ferrofin | 9443 | `127.0.0.1:8096` |
| Hedger | 9450 | `127.0.0.1:8083` (nginx) |
| Scryer | 9471 | `127.0.0.1:8686` |
| Stremio Local Debrid | 9474 | `127.0.0.1:7810` |
| SoulSync | 9476 | `127.0.0.1:8008` |
| Home Assistant | 9477 | LAN port 8123 |
| BookOrbit | 9478 | `127.0.0.1:3000` |

The localhost listeners are not opened in the firewall. Home Assistant also
allows direct LAN access for onboarding and device control.

## SoulSync

SoulSync handles music requests, downloads, library management, and playback in
Standalone mode. It runs in the shared `media` group. Application state lives in
`/srv/.state/soulsync`, raw downloads in `/srv/media/downloads/soulsync`, and new
imports in `/srv/media/library/music`. Keep `/srv/media/library/music-soulsync`
as an additional music library so earlier downloads remain available in place.
The service sandbox allows writes to both music roots. Existing hard links
are left intact, so in-place edits may also affect their linked copies.

Hiding podcasts, audiobooks, or video in the setup wizard is a UI preference;
it does not disable their backends.

Nix seeds paths and Standalone mode into `config.json`. SoulSync uses its
database as the primary configuration store after first boot, so apply changes
to an existing instance in the UI or API as well:

1. In **Settings → Library → Folders → Music**, set the main music library to
   `/srv/media/library/music` and keep `/srv/media/library/music-soulsync`
   under **Additional music libraries**.
2. In **Settings → Connections**, select **Standalone** as the music server.
   Run a library scan from **Tools** and verify an existing track plays.
3. Set the **Music requests** policy for each profile and verify a request
   downloads and imports into the main library. Remove any stale Lidarr
   application entry in Prowlarr.

yt-dlp is provided and updated through the Nix package. SoulSync's in-app
runtime updater is not compatible with this deployment and should not be used.

Configure download connections and credentials in SoulSync → Settings →
Connections. Secrets live in its encrypted state database, outside the Nix store.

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

## Stremio Local Debrid

`stremio-local-debrid` runs a Stremio addon that downloads Torrentio torrents on
Rivendell. Downloads continue to completion after the player closes, and later
plays reuse the on-disk cache. Clients play the cached HTTP stream over the
tailnet.

- Addon manifest: `https://srt-n01-rivendell.taila65e7f.ts.net:9474/<token>/manifest.json`
- Status dashboard: `https://srt-n01-rivendell.taila65e7f.ts.net:9474/<token>/`
- The token and both URLs are generated on first start. Read them with
  `sudo cat /var/lib/stremio-local-debrid/addon-url.txt`.
- Homepage links to the status dashboard through a runtime-generated
  environment file, so the token never enters the Nix store or the repo.
- Cache: `/srv/media/cache/stremio-debrid` (100 GiB budget, 10 GiB free-space
  reserve). The upstream module keeps the cache private to the `stremio` user
  (directory mode `0700`); existing downloads stay in place.
- Torrentio defaults to `https://torrentio.strem.fun/manifest.json`. Replace
  `settings.sources` in `services/stremio-local-debrid.nix` for public provider or
  filter settings. For credential-bearing URLs, use the upstream module's
  `configFile` option with a private runtime JSON file, never a Nix store path.
- Install the addon once in Stremio; the account syncs it to the other devices.
  Pick a "Local Cache" source to download and stream from Rivendell.
- The package and hardened NixOS service come from the `stremio-local-debrid`
  flake input, tracking `main` with a lockfile pin. Local configuration adds the
  Homepage environment-file adapter and Rivendell's media-mount safeguards.
- Torrent transfers use TCP; native uTP and WebRTC are intentionally unavailable.
- Migration reuses `/var/lib/stremio-local-debrid/token`, so addon URLs do not
  change and clients do not need to reinstall the addon. Back up this token and
  the state directory before deployment; the previous NixOS generation remains
  available for rollback.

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
`bookorbit.service`, then open the tailnet URL and create the admin account using
`sudo cat /var/lib/bookorbit/secrets/setup_bootstrap_token`. A previous
activation attempt stopped at PostgreSQL setup due to the template1 collation
mismatch; repair/back up first.

Migration/rollback: update or roll back the nixpkgs input and service config,
then apply. Database migrations run through `bookorbit-migrate` before the
server starts. Downgrades require a pre-upgrade database backup and restore.

Existing PostgreSQL `template1` has a glibc collation version mismatch (2.42 vs
2.44). BookOrbit does not alter the cluster; its database is provisioned by
NixOS from `template1` and will fail until `template1` is repaired. Operator repair only, after a backup:

```sh
sudo -u postgres sh -c 'umask 077; pg_dumpall -f /var/lib/postgresql/pre-collation-repair.sql'
sudo -u postgres psql -d template1 -c 'REINDEX DATABASE template1;'
sudo -u postgres psql -d postgres -c 'ALTER DATABASE template1 REFRESH COLLATION VERSION;'
```

Verify the backup is nonempty and mode `0600` before repairing, and store or
copy it off-host securely. `REINDEX` cannot run in a transaction. Only refresh
other databases such as `postgres` or `calco` after reviewing their indexes and
data; do not run a blanket refresh. No repair command is executed automatically.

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

## Declarative State

Nix declares the services through [nixarr](https://nixarr.com), native NixOS
modules, and separate application modules. Deployment handles:

- Service/firewall ports, Caddy access, and Homepage links.
- Media users/groups and state directories.
- qBittorrent paths, Web UI username, and PBKDF2 password hash.
- qBittorrent availability for Scryer's download client.
- Scryer service, state, library roots, and bootstrap administrator secret.
- Ferrofin service and in-place adoption of the Jellyfin database.
- BookOrbit service, runtime secrets, and shared library directories.
- Pi-hole upstreams and local DNS records.

Application accounts, pairing, and first-run database state are configured
through each service's section or its live UI. Back up state after setup and
before upgrades. Ferrofin keeps the
adopted Jellyfin state in `/srv/.state/ferrofin`, Scryer in
`/srv/.state/scryer`, and the remaining nixarr services (qBittorrent and
Prowlarr) in `/srv/.state/nixarr`. BookOrbit uses `/srv/.state/bookorbit` plus
its PostgreSQL database and runtime secrets. Other application state paths are
listed in `paths.nix`, with Hedger paths documented above. State backups do not
include media libraries such as `/srv/media/library/audiobooks`; back up media
separately.

## Media stack

Ferrofin and Scryer replace Jellyfin, Sonarr, Radarr, Bazarr, Seerr, and
Recyclarr. qBittorrent and Prowlarr remain.

- Ferrofin serves the adopted Jellyfin 12.4 database from
  `/srv/.state/ferrofin/data/data/jellyfin.db`. It listens on `0.0.0.0:8096`
  for LAN clients and at
  `https://srt-n01-rivendell.taila65e7f.ts.net:9443` through Caddy. It uses
  the upstream `jellyfin-web` and `jellyfin-ffmpeg`; those are frontend and
  transcode dependencies, not the Jellyfin server.
- Scryer uses `/srv/.state/scryer` and is exposed at
  `https://srt-n01-rivendell.taila65e7f.ts.net:9471`. The administrator is
  `scryer_admin`; the reserved `admin` account is disabled. Movies and Series
  use `/srv/media/library/{movies,shows}`, the global quality profile is `4k`
  with the Balanced persona, and qBittorrent, Prowlarr, and Ferrofin are
  connected. Keep `One Pace` unmonitored because OnePacerr owns that
  hardlinked tree.
- Pre-cutover backups remain in `/srv/.state/cutover-backups`; remove them
  after the soak period.

## Secrets

The qBittorrent Web UI password is encrypted with agenix and decrypted at
runtime to `/run/agenix/qbittorrentPassword`. Read it with
`sudo cat /run/agenix/qbittorrentPassword` when adding qBittorrent as Scryer's
download client; the qBittorrent username is `qbittorrent_admin`. The
`arr-secrets` group remains on the file for compatibility but currently has no
login users, so use `sudo`.

The Scryer bootstrap administrator username is `scryer_admin`; the password is
decrypted to `/run/agenix/scryerAdminPassword`. Scryer reads it through a
systemd credential when it seeds a new database. First login requires a
different password; later restarts keep the database password. The reserved
`admin` account is disabled by `SCRYER_DISABLE_DEFAULT_ADMIN` and does not
accept logins. Keep the agenix secret configured even after first login:
`LoadCredential` is evaluated on every start, and a missing secret leaves
Scryer unable to start.

OnePacerr runs directly as a native Node.js systemd service. It monitors One
Pace releases, queues missing or updated episodes in qBittorrent, and hard-links
completed downloads into the Ferrofin (Jellyfin-compatible) shows library. Both
its qBittorrent and Ferrofin passwords are decrypted by agenix under
`/run/agenix/` and passed to the service with systemd `LoadCredential`; neither
is copied into the Nix store.

The PBKDF2-SHA512 hash in `services/media/default.nix` is what qBittorrent stores — this is a
one-way hash, not a plaintext secret, and is safe in the Nix store.

To generate a new qBittorrent-compatible PBKDF2 hash from a plaintext password,
use Python on any machine (no Nix build needed):

```python
import hashlib, base64, os
password = b"your-new-password"
salt = os.urandom(16)
dk = hashlib.pbkdf2_hmac("sha512", password, salt, 100000)
print(f"@ByteArray({base64.b64encode(salt).decode()}:{base64.b64encode(dk).decode()})")
```

Prowlarr API keys are managed internally by nixarr. Use
`sudo nixarr list-api-keys` on the server to view them.
