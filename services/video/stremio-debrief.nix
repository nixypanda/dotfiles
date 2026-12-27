{
  config,
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (homelab) localUrl tailnetUrl;
  ports = config.homelab.services;
  stateDir = config.services.stremio-debrief.stateDir;
in
{
  homelab.mediaServices = [ "stremio-debrief" ];

  services.stremio-debrief = {
    enable = true;
    user = "stremio-debrief";
    group = "media";
    cacheDir = paths.cache.stremioDebrief;
    # HTTP stays localhost-only behind Caddy; only the peer port is opened below.
    openFirewall = false;
    backend = "native";
    native.listenPort = ports.stremioDebrief.peer;

    settings = {
      host = "127.0.0.1";
      port = ports.stremioDebrief.local;
      baseUrl = tailnetUrl ports.stremioDebrief.tailnet;
      maxCacheBytes = 200 * 1024 * 1024 * 1024;
      minFreeBytes = 10 * 1024 * 1024 * 1024;
      sources = [
        {
          name = "Torrentio";
          manifestUrl = "https://torrentio.strem.fun/manifest.json";
        }
      ];
    };
  };

  # DHT uses UDP on the same port. Incoming peers also need it forwarded on the router.
  networking.firewall.allowedTCPPorts = [ ports.stremioDebrief.peer ];
  networking.firewall.allowedUDPPorts = [ ports.stremioDebrief.peer ];

  systemd.tmpfiles.rules = [
    "f ${stateDir}/dashboard.env 0600 stremio-debrief media - -"
  ];

  systemd.services.stremio-debrief.preStart = lib.mkAfter ''
    umask 077
    dashboard_env=${lib.escapeShellArg "${stateDir}/dashboard.env"}
    trap 'rm -f "$dashboard_env.tmp"' EXIT
    ${lib.getExe pkgs.jq} -r \
      --arg monitor "${localUrl ports.stremioDebrief.local}" \
      '"STREMIO_DEBRIEF_URL=\(.baseUrl | rtrimstr("/"))/\(.token)/",
       "STREMIO_DEBRIEF_MONITOR=\($monitor)/\(.token)/"' \
      "$STREMIO_DEBRIEF_CONFIG" > "$dashboard_env.tmp"
    chmod 600 "$dashboard_env.tmp"
    mv -f "$dashboard_env.tmp" "$dashboard_env"
    trap - EXIT
  '';
}
