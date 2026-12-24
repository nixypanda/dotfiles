{
  config,
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (homelab) services tailnetUrl;
  stateDir = paths.state.scryer;
in
{
  homelab.mediaServices = [ "scryer" ];

  # Bootstrap password for scryer_admin: only seeds a new database (first
  # login must change it), but LoadCredential below is evaluated on every
  # start, so keep this secret configured even after first login or Scryer
  # will not start.
  age.secrets.scryerAdminPassword = {
    file = ../secrets/scryer-admin-password.age;
    owner = "root";
    group = "root";
    mode = "0400";
  };

  systemd.tmpfiles.rules = [
    "d ${stateDir} 0700 scryer media - -"
  ];

  systemd.services.scryer = {
    description = "Scryer media manager";
    wantedBy = [ "multi-user.target" ];
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    unitConfig = {
      StartLimitIntervalSec = 300;
      StartLimitBurst = 10;
    };

    environment = {
      HOME = stateDir;
      RUST_LOG = "info";
      SCRYER_ADMIN_PASSWORD_FILE = "/run/credentials/scryer.service/admin-password";
      SCRYER_ADMIN_USERNAME = "scryer_admin";
      SCRYER_ANIME_PATH = paths.library.anime;
      SCRYER_DISABLE_DEFAULT_ADMIN = "true";
      SCRYER_AUTH_ENABLED = "true";
      SCRYER_BIND = "127.0.0.1:${toString services.scryer.local}";
      SCRYER_DISABLE_SELF_UPGRADE = "1";
      # The MCP endpoint defaults on; pin it so a UI toggle cannot turn it off.
      SCRYER_MCP_ENABLED = "true";
      SCRYER_MOVIES_PATH = paths.library.movies;
      SCRYER_OPEN_BROWSER = "0";
      SCRYER_PUBLIC_URL = tailnetUrl services.scryer.tailnet;
      SCRYER_RATE_LIMIT_TRUSTED_PROXY_IPS = "127.0.0.1";
      SCRYER_SERIES_PATH = paths.library.shows;
      SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
      TZ = config.time.timeZone;
    };

    serviceConfig = {
      Type = "simple";
      User = "scryer";
      Group = "media";
      UMask = "0002";
      ExecStart = "${lib.getExe pkgs.scryer} --data-dir ${stateDir}";
      LoadCredential = [
        "admin-password:${config.age.secrets.scryerAdminPassword.path}"
      ];
      Restart = "on-failure";
      RestartSec = 5;
      TimeoutStopSec = 60;
      Slice = "background.slice";
      MemoryHigh = "1G";
      MemoryMax = "1536M";

      PrivateDevices = true;
      RemoveIPC = true;
      RestrictSUIDSGID = true;

      ReadWritePaths = [
        paths.mediaRoot
        stateDir
      ];

      CapabilityBoundingSet = "";
      LockPersonality = true;
      NoNewPrivileges = true;
      PrivateTmp = true;
      ProtectClock = true;
      ProtectControlGroups = true;
      ProtectHome = true;
      ProtectHostname = true;
      ProtectKernelLogs = true;
      ProtectKernelModules = true;
      ProtectKernelTunables = true;
      ProtectSystem = "strict";
      RestrictAddressFamilies = [
        "AF_INET"
        "AF_INET6"
        "AF_NETLINK"
        "AF_UNIX"
      ];
      RestrictNamespaces = true;
      RestrictRealtime = true;
      SystemCallArchitectures = "native";
    };
  };

  users.users.scryer = {
    isSystemUser = true;
    group = "media";
    description = "Scryer media manager";
  };
}
