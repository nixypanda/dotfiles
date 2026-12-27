{
  config,
  homelab,
  lib,
  pkgs,
  ...
}:

let
  inherit (homelab) tailnetHost tailnetUrl;
  ports = config.homelab.services;
  stateDir = "/var/lib/babybuddy";
  secretsDir = "${stateDir}/secrets";
  mediaDir = "${stateDir}/media";

  start = pkgs.writeShellScript "babybuddy-start" ''
    set -eu
    for name in secret_key initial_admin_password; do
      file=${secretsDir}/$name
      if [ ! -s "$file" ]; then
        (umask 077; ${lib.getExe pkgs.openssl} rand -hex 32 > "$file.tmp")
        mv -f "$file.tmp" "$file"
      fi
    done
    SECRET_KEY=$(cat ${secretsDir}/secret_key)
    export SECRET_KEY

    # Creates the admin account when there is none.
    INITIAL_ADMIN_USERNAME=baby_buddy_admin \
    INITIAL_ADMIN_PASSWORD=$(cat ${secretsDir}/initial_admin_password) \
      ${lib.getExe' pkgs.babybuddy "babybuddy-manage"} migrate --noinput

    exec ${lib.getExe pkgs.babybuddy} \
      --bind 127.0.0.1:${toString ports.babybuddy.local} \
      --workers 2 \
      --no-control-socket
  '';
in
{
  users.users.babybuddy = {
    isSystemUser = true;
    group = "babybuddy";
    home = stateDir;
  };
  users.groups.babybuddy = { };

  # Caddy serves the uploaded photos, so it can reach that folder and no other.
  # Setgid passes its group on to new subfolders.
  systemd.tmpfiles.rules = [
    "d ${stateDir} 0711 babybuddy babybuddy - -"
    "d ${secretsDir} 0700 babybuddy babybuddy - -"
    "d ${mediaDir} 2750 babybuddy caddy - -"
  ];

  systemd.services.babybuddy = {
    description = "Baby Buddy";
    wantedBy = [ "multi-user.target" ];
    after = [ "network.target" ];

    environment = {
      ALLOWED_HOSTS = "${tailnetHost},127.0.0.1";
      CSRF_COOKIE_SECURE = "True";
      CSRF_TRUSTED_ORIGINS = tailnetUrl ports.babybuddy.tailnet;
      DB_NAME = "${stateDir}/db.sqlite3";
      MEDIA_ROOT = mediaDir;
      SECURE_PROXY_SSL_HEADER = "True";
      SESSION_COOKIE_SECURE = "True";
    };

    serviceConfig = {
      User = "babybuddy";
      Group = "babybuddy";
      UMask = "0027";
      ExecStart = start;
      Restart = "on-failure";
      RestartSec = 5;
      MemoryHigh = "512M";
      MemoryMax = "768M";
      ReadWritePaths = [ stateDir ];

      CapabilityBoundingSet = "";
      LockPersonality = true;
      NoNewPrivileges = true;
      PrivateDevices = true;
      PrivateTmp = true;
      ProtectClock = true;
      ProtectControlGroups = true;
      ProtectHome = true;
      ProtectHostname = true;
      ProtectKernelLogs = true;
      ProtectKernelModules = true;
      ProtectKernelTunables = true;
      ProtectSystem = "strict";
      RemoveIPC = true;
      RestrictAddressFamilies = [
        "AF_INET"
        "AF_INET6"
        "AF_UNIX"
      ];
      RestrictNamespaces = true;
      RestrictRealtime = true;
      RestrictSUIDSGID = true;
      SystemCallArchitectures = "native";
    };
  };
}
