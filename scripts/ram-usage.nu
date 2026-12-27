#!/usr/bin/env nu

# Keep this list in sync with services/ when adding units.
const services = [
    [unit name runtime];
    [babybuddy "Baby Buddy" Python]
    [bookorbit BookOrbit Node.js]
    [caddy Caddy Go]
    [calco-backend "Calco backend" Rust]
    [pacekeeper pacekeeper Rust]
    [ferrofin Ferrofin Rust]
    [glance Glance Go]
    [hedger-mine Hedger Haskell]
    [home-assistant "Home Assistant" Python]
    [lidarr Lidarr .NET]
    [nginx Nginx C/C++]
    [paisa-mine Paisa Go]
    [pihole-ftl "Pi-hole FTL" C/C++]
    [postgresql PostgreSQL C/C++]
    [prowlarr Prowlarr ASP.NET]
    [qbittorrent qBittorrent C/C++]
    [qui Qui Go]
    [rex-login-server "Rex login server" Go]
    [scryer Scryer Rust]
    [slskd slskd .NET]
    [octo Octo Rust]
    [octo-sonic "Octo sound analysis" Rust]
    [octo-yt-dlp-shim "Octo yt-dlp shim" Python]
    [stremio-debrief "Stremio Debrief" Rust]
    [stretchco-backend "StretchCo backend" Rust]
    [vaultwarden Vaultwarden Rust]
]

# The server's login shell is Bash, so only collection runs there. It emits
# tab-separated records tagged by their first field.
const collector = r#'
set -euo pipefail
export LC_ALL=C

printf 'host\t%s\n' "$(hostname)"
awk '{ printf "uptime\t%d\n", $1 }' /proc/uptime
awk '{ sub(":", "", $1); printf "mem\t%s\t%s\n", $1, $2 }' /proc/meminfo

for unit in "$@"; do
  cgroup=$(systemctl show -p ControlGroup --value "$unit.service" 2>/dev/null || true)
  if [[ -z "$cgroup" || "$cgroup" == "/" ]]; then
    continue
  fi
  dir=/sys/fs/cgroup$cgroup
  current=$(cat "$dir/memory.current" 2>/dev/null || echo 0)
  anon=$(awk '$1 == "anon" { print $2 }' "$dir/memory.stat" 2>/dev/null || echo 0)
  file=$(awk '$1 == "file" { print $2 }' "$dir/memory.stat" 2>/dev/null || echo 0)
  swap=$(cat "$dir/memory.swap.current" 2>/dev/null || echo 0)
  printf 'service\t%s\t%s\t%s\t%s\t%s\n' "$unit" "$anon" "$swap" "$file" "$current"
done
'#

def fail [message: string] {
    print --stderr $"ram-usage: ($message)"
    exit 1
}

def collect-stats [host: string, user: string, key: string] {
    let result = $collector
        | ^ssh -i $key -o BatchMode=yes -o ConnectTimeout=10 -- $"($user)@($host)" $"bash -s -- ($services.unit | str join ' ')"
        | complete
    if $result.exit_code != 0 {
        fail $"collecting from ($host) failed: ($result.stderr | str trim)"
    }
    $result.stdout | lines | each { split row "\t" }
}

def bytes []: string -> filesize {
    into int | into filesize
}

def pretty-uptime []: int -> string {
    let minutes = $in // 60
    let parts = [
        [count unit];
        [($minutes // 1440) day]
        [($minutes mod 1440 // 60) hour]
        [($minutes mod 60) minute]
    ]
    $parts
    | skip while { $in.count == 0 }
    | default --empty [($parts | last)]
    | first 2
    | each { $"($in.count) ($in.unit)(if $in.count == 1 { '' } else { 's' })" }
    | str join ", "
}

def percent-of [total: filesize]: filesize -> string {
    let share = if $total > 0b { $in / $total * 100 } else { 0.0 }
    $"($share | into string --decimals 1)%" | fill --alignment right --width 6
}

# Filesize formatting truncates to the configured precision, so round first.
def round-sizes []: table -> table {
    update cells {|cell|
        if ($cell | describe) == filesize { ($cell / 1MiB | math round) * 1MiB } else { $cell }
    }
}

def show []: table -> nothing {
    print ($in | round-sizes | table --index false --width 120)
}

# Show live per-service and per-runtime RAM use on a NixOS host.
def main [host: string, user?: string] {
    $env.config.table.mode = "rounded"
    $env.config.footer_mode = "never"
    $env.config.filesize = {unit: "MiB", precision: 0}

    let user = $user | default ($env.USER? | default nixypanda)
    let key = $env.RAM_USAGE_SSH_KEY? | default ($env.HOME | path join .ssh rivendell-ssh-key)
    if not ($key | path exists) {
        fail $"SSH key not found: ($key)"
    }

    let records = collect-stats $host $user $key
    let hostname = $records | where $it.0 == host | get 0.1
    let uptime = $records | where $it.0 == uptime | get 0.1 | into int
    let mem = $records
        | where $it.0 == mem
        | reduce --fold {} {|row, acc| $acc | insert $row.1 (($row.2 | into int) * 1KiB) }

    let usage = $records
        | where $it.0 == service
        | each {|row|
            let service = $services | where unit == $row.1 | first
            {
                Service: $service.name
                Runtime: $service.runtime
                RAM: ($row.2 | bytes)
                Swap: ($row.3 | bytes)
                Cache: ($row.4 | bytes)
                Cgroup: ($row.5 | bytes)
            }
        }
        | sort-by RAM --reverse
    if ($usage | is-empty) {
        fail $"none of the known services are running on ($host)"
    }
    let total = $usage | select RAM Swap Cache Cgroup | math sum

    print $"($hostname) · up ($uptime | pretty-uptime)"
    [
        {
            Memory: RAM
            Total: $mem.MemTotal
            Used: ($mem.MemTotal - $mem.MemAvailable)
            Cache: ($mem.Buffers + $mem.Cached + $mem.SReclaimable)
            Free: $mem.MemFree
            Available: $mem.MemAvailable
        }
        {
            Memory: Swap
            Total: $mem.SwapTotal
            Used: ($mem.SwapTotal - $mem.SwapFree)
            Cache: $mem.SwapCached
            Free: $mem.SwapFree
            Available: $mem.SwapFree
        }
    ] | show

    $usage | append ({Service: Total, Runtime: ""} | merge $total) | show

    $usage
    | group-by Runtime --to-table
    | each {|group|
        let ram = $group.items.RAM | math sum
        {
            Runtime: $group.Runtime
            RAM: $ram
            Share: ($ram | percent-of $total.RAM)
            Services: ($group.items | length)
        }
    }
    | sort-by RAM --reverse
    | append {
        Runtime: Total
        RAM: $total.RAM
        Share: ($total.RAM | percent-of $total.RAM)
        Services: ($usage | length)
    }
    | show

    let missing = $services.name | where $it not-in $usage.Service
    if ($missing | is-not-empty) {
        print $"Not running: ($missing | str join ', ')"
    }

    print "RAM is cgroup anonymous memory; Cache is reclaimable page cache."
    print "Cgroup includes anonymous, cache, and kernel memory."
}
