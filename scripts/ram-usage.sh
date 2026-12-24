#!/usr/bin/env bash
# Print live per-service and per-runtime memory use on a NixOS host.
#
# Usage: scripts/ram-usage.sh <host> [user]
#
# The justfile resolves host aliases and the SSH user from the flake registry.
# Memory is read from systemd cgroups, so no sudo access is required.
set -euo pipefail

if [[ $# -lt 1 || $# -gt 2 ]]; then
	echo "usage: $0 <host> [user]" >&2
	exit 2
fi

host=$1
user=${2:-${USER:-nixypanda}}
key=${RAM_USAGE_SSH_KEY:-${HOME}/.ssh/github-key}

if [[ ! -r "$key" ]]; then
	echo "ram-usage: cannot read SSH key: $key" >&2
	exit 1
fi

ssh -i "$key" -o BatchMode=yes -o ConnectTimeout=10 -- "$user@$host" 'bash -s' <<'REMOTE'
set -euo pipefail
export LC_ALL=C

# Keep this list and the runtime map in sync with services/ when adding units.
units=(
  bookorbit
  caddy
  calco-backend
  pacekeeper
  ferrofin
  glance
  hedger-mine
  home-assistant
  lidarr
  navidrome
  nginx
  paisa-mine
  pihole-ftl
  postgresql
  prowlarr
  qbittorrent
  qui
  rex-login-server
  scryer
  slskd
  octo
  octo-sonic
  octo-yt-dlp-shim
  stremio-debrief
  stretchco-backend
  vaultwarden
)

declare -A names=(
  [bookorbit]='BookOrbit'
  [caddy]='Caddy'
  [calco-backend]='Calco backend'
  [pacekeeper]='pacekeeper'
  [ferrofin]='Ferrofin'
  [glance]='Glance'
  [hedger-mine]='Hedger'
  [home-assistant]='Home Assistant'
  [lidarr]='Lidarr'
  [navidrome]='Navidrome'
  [nginx]='Nginx'
  [paisa-mine]='Paisa'
  [pihole-ftl]='Pi-hole FTL'
  [postgresql]='PostgreSQL'
  [prowlarr]='Prowlarr'
  [qbittorrent]='qBittorrent'
  [qui]='Qui'
  [rex-login-server]='Rex login server'
  [scryer]='Scryer'
  [slskd]='slskd'
  [octo]='Octo'
  [octo-sonic]='Octo sound analysis'
  [octo-yt-dlp-shim]='Octo yt-dlp shim'
  [stremio-debrief]='Stremio Debrief'
  [stretchco-backend]='StretchCo backend'
  [vaultwarden]='Vaultwarden'
)

declare -A runtimes=(
  [bookorbit]=Node.js
  [caddy]=Go
  [calco-backend]=Rust
  [pacekeeper]=Rust
  [ferrofin]=Rust
  [glance]=Go
  [hedger-mine]=Haskell
  [home-assistant]=Python
  [lidarr]=.NET
  [navidrome]=Go
  [nginx]=C/C++
  [paisa-mine]=Go
  [pihole-ftl]=C/C++
  [postgresql]=C/C++
  [prowlarr]=ASP.NET
  [qbittorrent]=C/C++
  [qui]=Go
  [rex-login-server]=Go
  [scryer]=Rust
  [slskd]=.NET
  [octo]=Rust
  [octo-sonic]=Rust
  [octo-yt-dlp-shim]=Python
  [stremio-debrief]=Rust
  [stretchco-backend]=Rust
  [vaultwarden]=Rust
)

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

missing=()
for unit in "${units[@]}"; do
  name=${names[$unit]:-$unit}
  cgroup=$(systemctl show -p ControlGroup --value "$unit.service" 2>/dev/null || true)
  if [[ -z "$cgroup" || "$cgroup" == "/" ]]; then
    missing+=("$name")
    continue
  fi

  current=$(cat "/sys/fs/cgroup${cgroup}/memory.current" 2>/dev/null || echo 0)
  anon=$(awk '$1 == "anon" { print $2 }' "/sys/fs/cgroup${cgroup}/memory.stat" 2>/dev/null || echo 0)
  file=$(awk '$1 == "file" { print $2 }' "/sys/fs/cgroup${cgroup}/memory.stat" 2>/dev/null || echo 0)
  swap=$(cat "/sys/fs/cgroup${cgroup}/memory.swap.current" 2>/dev/null || echo 0)

  printf '%s\t%s\t%s\t%s\t%s\t%s\n' \
    "$name" "${runtimes[$unit]:-Other}" "$anon" "$file" "$swap" "$current" >> "$tmp/services"
done

read -r total avail memfree buffers cached sreclaim swaptotal swapfree < <(
  awk '
    /^MemTotal:/ { total = $2 }
    /^MemAvailable:/ { avail = $2 }
    /^MemFree:/ { free = $2 }
    /^Buffers:/ { buffers = $2 }
    /^Cached:/ { cached = $2 }
    /^SReclaimable:/ { sreclaim = $2 }
    /^SwapTotal:/ { swaptotal = $2 }
    /^SwapFree:/ { swapfree = $2 }
    END {
      printf "%d %d %d %d %d %d %d %d\n",
        total, avail, free, buffers, cached, sreclaim, swaptotal, swapfree
    }
  ' /proc/meminfo
)

used=$((total - avail))
cache=$((buffers + cached + sreclaim))
swapused=$((swaptotal - swapfree))
uptime_pretty=$(awk '
  {
    seconds = int($1)
    days = int(seconds / 86400)
    hours = int((seconds % 86400) / 3600)
    minutes = int((seconds % 3600) / 60)
    if (days > 0) {
      printf "%d day%s, %d hour%s", days, days == 1 ? "" : "s", hours, hours == 1 ? "" : "s"
    } else if (hours > 0) {
      printf "%d hour%s, %d minute%s", hours, hours == 1 ? "" : "s", minutes, minutes == 1 ? "" : "s"
    } else {
      printf "%d minute%s", minutes, minutes == 1 ? "" : "s"
    }
  }
' /proc/uptime)

printf '%s · up %s\n\n' "$(hostname)" "${uptime_pretty:-unknown}"
awk -v total="$total" -v used="$used" -v cache="$cache" -v memfree="$memfree" \
  -v avail="$avail" -v swapused="$swapused" -v swaptotal="$swaptotal" '
  BEGIN {
    g = 1024 * 1024
    m = 1024
    printf "RAM   %.1f GiB total · %.1f GiB used · %.1f GiB cache · %.1f GiB free · %.1f GiB available\n",
      total / g, used / g, cache / g, memfree / g, avail / g
    if (swaptotal > 0) {
      printf "Swap  %.0f MiB used of %.1f GiB\n", swapused / m, swaptotal / g
    } else {
      print "Swap  none"
    }
  }
'

sort -t $'\t' -k3,3nr "$tmp/services" > "$tmp/services.sorted"

echo
printf '%-24s %-12s %8s %8s %8s %10s\n' 'Service' 'Runtime' 'RAM' 'Swap' 'Cache' 'Cgroup'
printf '%-24s %-12s %8s %8s %8s %10s\n' '' '' '(MiB)' '(MiB)' '(MiB)' '(MiB)'
awk -F'\t' -v M=1048576 '
  {
    printf "%-24s %-12s %8.0f %8.0f %8.0f %10.0f\n", $1, $2, $3 / M, $5 / M, $4 / M, $6 / M
    ram += $3
    swap += $5
    cache += $4
    total += $6
  }
  END {
    printf "%-24s %-12s %8.0f %8.0f %8.0f %10.0f\n", "Total", "", ram / M, swap / M, cache / M, total / M
  }
' "$tmp/services.sorted"

total_mib=$(awk -F'\t' -v M=1048576 '{ sum += $3 } END { printf "%.0f", sum / M }' "$tmp/services")
awk -F'\t' -v M=1048576 '{ resident[$2] += $3; count[$2]++ } END { for (name in resident) printf "%s\t%.0f\t%d\n", name, resident[name] / M, count[name] }' \
  "$tmp/services" | sort -t $'\t' -k2,2nr > "$tmp/runtimes"
total_services=$(awk -F'\t' '{ sum += $3 } END { printf "%d", sum }' "$tmp/runtimes")

echo
printf '%-12s %11s %8s %8s\n' 'Runtime' 'Resident' 'Share' 'Services'
while IFS=$'\t' read -r runtime mib count; do
  awk -v name="$runtime" -v mib="$mib" -v count="$count" -v total="$total_mib" '
    BEGIN {
      share = total > 0 ? mib / total * 100 : 0
      printf "%-12s %7.0f MiB %7.1f%% %8d\n", name, mib, share, count
    }
  '
done < "$tmp/runtimes"
awk -v total="$total_mib" -v count="$total_services" 'BEGIN { printf "%-12s %7.0f MiB %7.1f%% %8d\n", "Total", total, 100.0, count }'

if ((${#missing[@]})); then
  echo
  printf 'Not running: %s\n' "${missing[*]}"
fi

echo
echo 'RAM is cgroup anonymous memory; Cache is reclaimable page cache.'
echo 'Cgroup includes anonymous, cache, and kernel memory.'
REMOTE
