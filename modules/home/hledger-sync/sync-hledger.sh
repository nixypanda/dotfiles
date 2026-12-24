#!/bin/sh
set -eu

source_dir="/Users/nixypanda/Library/Mobile Documents/com~apple~CloudDocs/Money/ledger"
remote="nixypanda@srt-n01-rivendell"
remote_dir="/srv/hledger"
ssh_key="/Users/nixypanda/.ssh/rivendell-ssh-key"
ssh_cmd="ssh -i ${ssh_key} -o StrictHostKeyChecking=accept-new"
ssh_interactive_cmd="ssh -tt -i ${ssh_key} -o StrictHostKeyChecking=accept-new"

refresh_services() {
  # Reloading Paisa imports the journals; restarting it drops its cached results.
  ${ssh_interactive_cmd} "${remote}" "
    set -e
    if systemctl cat hedger-mine.service >/dev/null 2>&1; then
      sudo systemctl reload hedger-mine
    fi
    sudo systemctl reload paisa-mine
    sudo systemctl restart paisa-mine
  "
}

sync_tracked_files() {
  git -C "${source_dir}" ls-files -- \
    journals 'prices/*.ledger' 'hedger/hedger-*.yaml' paisa/paisa-mine.yaml |
    rsync -rltD --files-from=- --omit-dir-times --no-perms --no-owner --no-group -e "${ssh_cmd}" \
    "${source_dir}/" \
    "${remote}:${remote_dir}/"

  # Hedger and Paisa run as separate users in the hledger group, and rsync preserves
  # iCloud's private directory permissions.
  ${ssh_cmd} "${remote}" "
    set -eu
    find '${remote_dir}/journals' '${remote_dir}/prices' '${remote_dir}/hedger' '${remote_dir}/paisa' \\
      -user nixypanda -exec chgrp hledger {} + -exec chmod g+rX {} +
    find '${remote_dir}/journals' '${remote_dir}/prices' '${remote_dir}/hedger' '${remote_dir}/paisa' \\
      -user nixypanda -type d -exec chmod g+s {} +
  "
}

sync_tracked_files
refresh_services
