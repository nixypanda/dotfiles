{
  config,
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (homelab) tailnetUrl;
  ports = config.homelab.services;
  stateDir = paths.state.ferrofin;
  webDir = "${pkgs.jellyfin-web}/share/jellyfin-web";
  ffmpeg = pkgs.jellyfin-ffmpeg;
in
{
  homelab.mediaServices = [ "ferrofin" ];

  networking.firewall = {
    allowedTCPPorts = [ ports.ferrofin.local ];
    allowedUDPPorts = [ 7359 ];
  };

  systemd.tmpfiles.rules = [
    "d ${stateDir} 0700 ferrofin media - -"
  ];

  systemd.services.ferrofin = {
    description = "Ferrofin media server";
    wantedBy = [ "multi-user.target" ];
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];

    unitConfig = {
      ConditionPathExists = [
        "${stateDir}/config"
        "${stateDir}/data/data/jellyfin.db"
      ];
      StartLimitIntervalSec = 300;
      StartLimitBurst = 10;
    };

    environment = {
      FERROFIN_BIND_ADDR = "0.0.0.0";
      FERROFIN_CACHE_DIR = "${stateDir}/cache";
      FERROFIN_CONFIG_DIR = "${stateDir}/config";
      FERROFIN_DATA_DIR = "${stateDir}/data";
      FERROFIN_FFMPEG_PATH = "${ffmpeg}/bin/ffmpeg";
      FERROFIN_FFPROBE_PATH = "${ffmpeg}/bin/ffprobe";
      FERROFIN_LOG_FORMAT = "text";
      FERROFIN_PORT = toString ports.ferrofin.local;
      FERROFIN_PUBLISHED_URL = tailnetUrl ports.ferrofin.tailnet;
      FERROFIN_WEB_DIR = webDir;
      HOME = stateDir;
      SSL_CERT_FILE = "/etc/ssl/certs/ca-certificates.crt";
      TZ = config.time.timeZone;
    };

    serviceConfig = {
      Type = "simple";
      User = "ferrofin";
      Group = "media";
      UMask = "0002";
      ExecStartPre = "${pkgs.coreutils}/bin/test ! -e ${stateDir}/data/ferrofin.db";
      ExecStart = lib.getExe pkgs.ferrofin;
      Restart = "on-failure";
      RestartSec = 5;
      SupplementaryGroups = [
        "render"
        "video"
      ];
      TimeoutStopSec = 60;
      CPUWeight = 200;
      MemoryHigh = "4G";
      MemoryMax = "6G";
      # A transcode that hits the limit should not take the server down too.
      OOMPolicy = "continue";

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

  users.users.ferrofin = {
    isSystemUser = true;
    group = "media";
    description = "Ferrofin media server";
  };
}
