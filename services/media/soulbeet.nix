{
  config,
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  ports = homelab.services;
  stateDir = paths.state.soulbeet;
in
{
  age.secrets.soulbeetEnv = {
    file = ../secrets/soulbeet.env.age;
    owner = "root";
    group = "root";
    mode = "0400";
  };

  users.users.soulbeet = {
    isSystemUser = true;
    group = "media";
    home = stateDir;
    createHome = false;
    shell = "${pkgs.shadow}/bin/nologin";
  };

  systemd.tmpfiles.rules = [
    "d ${stateDir} 0700 soulbeet media - -"
  ];

  systemd.services.soulbeet = {
    description = "Soulbeet music discovery, download and library tagging server";
    wantedBy = [ "multi-user.target" ];
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];
    unitConfig = {
      StartLimitIntervalSec = 300;
      StartLimitBurst = 10;
    };

    environment = {
      HOME = stateDir;
      DATABASE_URL = "sqlite:${stateDir}/soulbeet.db";
      PORT = toString ports.soulbeet.local;
      IP = "127.0.0.1";
      DOWNLOAD_PATH = paths.downloads.soulbeet;
      NAVIDROME_URL = homelab.localUrl ports.navidrome.local;
      NAVIDROME_MUSIC_PATH = paths.library.music;
      SLSKD_URL = homelab.localUrl ports.slskd.local;
      BEETS_ALBUM_MODE = "auto";
      PUBLIC_URL = homelab.tailnetUrl ports.soulbeet.tailnet;
      TRUST_PROXY_HEADERS = "true";
      # Upstream defaults the MCP endpoint ON.
      MCP = "on";
      SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
      TZ = "Asia/Kolkata";
    };

    serviceConfig = {
      Type = "simple";
      User = "soulbeet";
      Group = "media";
      WorkingDirectory = stateDir;
      UMask = "0002";
      ExecStart = "${lib.getExe pkgs.soulbeet}";
      EnvironmentFile = [ config.age.secrets.soulbeetEnv.path ];
      Restart = "on-failure";
      RestartSec = 5;
      TimeoutStopSec = 60;

      PrivateDevices = true;
      RemoveIPC = true;
      RestrictSUIDSGID = true;

      ReadWritePaths = [
        stateDir
        paths.downloads.soulbeet
        paths.library.music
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
}
