remote="nixypanda@srt-n01-rivendell"
source_repo="sftp:${remote}:/var/backup/restic"
# nixpkgs' restic brings its own ssh, which rejects UseKeychain in ~/.ssh/config.
sftp_command="/usr/bin/ssh -i ${HOME}/.ssh/rivendell-ssh-key -o BatchMode=yes -o ConnectTimeout=20 ${remote} -s sftp"
max_age_days=3

export RESTIC_REPOSITORY="${HOME}/Library/Mobile Documents/com~apple~CloudDocs/Backups/rivendell"
export RESTIC_PASSWORD_COMMAND="age --decrypt -i ${HOME}/.ssh/homelab-backup-key ${HOME}/.dotfiles/services/secrets/restic-password.age"
export RESTIC_FROM_PASSWORD_COMMAND="$RESTIC_PASSWORD_COMMAND"

fail() {
  echo "$1" >&2
  /usr/bin/osascript -e "display notification \"$1\" with title \"Homelab backups\"" || true
  exit 1
}

# --no-lock because the server's repository is read-only to this user.
from_server() {
  restic "$@" --no-lock --from-repo "$source_repo" -o sftp.command="$sftp_command"
}

if [ ! -e "$RESTIC_REPOSITORY/config" ]; then
  # Matching chunker parameters let copied snapshots deduplicate.
  from_server init --copy-chunker-params ||
    fail "Could not create the iCloud backup repository"
fi

restic unlock

# Being offline is routine; only the age check below is worth a notification.
from_server copy || echo "could not copy from the server" >&2

# Weekly and monthly count the current period too, so 3 keeps two past ones.
# Keep in sync with services/infra/backup.nix.
restic forget --prune --group-by host \
  --keep-daily 2 --keep-weekly 3 --keep-monthly 3
restic check || fail "The iCloud backup repository failed its integrity check"

newest=$(restic snapshots --json | jq -r 'map(.time) | max // "1970-01-01"')
age_days=$((($(date +%s) - $(date -d "$newest" +%s)) / 86400))
if [ "$age_days" -ge "$max_age_days" ]; then
  fail "No new Rivendell backup for ${max_age_days} days"
fi
