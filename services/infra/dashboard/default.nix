{
  config,
  homelab,
  paths,
  pkgs,
  ...
}:
let
  inherit (homelab)
    localUrl
    tailnetUrl
    ;
  ports = config.homelab.services;

  assets = pkgs.runCommand "glance-assets" { } ''
    mkdir -p $out
    cp ${pkgs.paisa.src}/brand/logo.svg $out/paisa.svg
    cp ${pkgs.bookorbit}/lib/bookorbit/public/pwa-icon-source.svg $out/bookorbit.svg
    cp ${config.services.calco.frontendPackage}/share/calco/web/favicon.svg $out/calco.svg
    cp ${config.services.stretchco.frontendPackage}/share/stretchco/web/favicon.svg $out/stretchco.svg
    cp ${pkgs.babybuddy}/share/babybuddy/static/babybuddy/root/favicon.svg $out/babybuddy.svg
    cp ${config.services.hedger.frontendPackage}/share/hedger/icon.svg $out/hedger.svg
    cp ${pkgs.octo}/share/octo/Assets/octo_logo.png $out/octo.png
    cp ${pkgs.vaultwarden.webvault}/share/vaultwarden/vault/images/android-chrome-192x192.png $out/vaultwarden.png
    cp ${./pacekeeper.svg} $out/pacekeeper.svg
    cp ${./theme-sync.js} $out/theme-sync.js
    ln -s ${paths.backupStatus} $out/backup.json
  '';

  themeSyncVersion = builtins.substring 0 12 (builtins.hashFile "sha256" ./theme-sync.js);

  release = repository: package: ref: {
    inherit repository ref;
    inherit (package) version;
    name = baseNameOf repository;
    installed = "releases/tags/${ref}";
    latest = "releases/latest";
  };

  trackedPackages = [
    (release "scryer-media/scryer" pkgs.scryer "scryer-v${pkgs.scryer.version}")
    (release "mangoleaf/ferrofin" pkgs.ferrofin "v${pkgs.ferrofin.version}")
    (release "winters27/octo" pkgs.octo pkgs.octo.version)
    (release "babybuddy/babybuddy" pkgs.babybuddy "v${pkgs.babybuddy.version}")
    (release "bitwarden/agent-access" pkgs.aac "v${pkgs.aac.version}")
    (release "kirtan-shah/nowplaying-cli" pkgs.nowplaying-cli pkgs.nowplaying-cli.src.tag)
    (release "anomalyco/opencode" pkgs.opencode "v${pkgs.opencode.version}")
    (release "juev/hledger-lsp" pkgs.hledger-lsp pkgs.hledger-lsp.src.tag)
  ];
in
{
  services.glance = {
    enable = true;
    # Written by stremio-debrief, so its token never enters the Nix store.
    environmentFile = "/var/lib/stremio-debrief/dashboard.env";

    settings = {
      server = {
        host = "127.0.0.1";
        port = ports.dashboard.local;
        proxied = true;
        assets-path = "${assets}";
      };

      document.head = ''<script src="/assets/theme-sync.js?v=${themeSyncVersion}"></script>'';

      pages = [
        {
          name = "Rivendell";
          hide-desktop-navigation = true;
          columns = [
            {
              size = "small";
              widgets = [
                {
                  type = "server-stats";
                  servers = [
                    {
                      type = "local";
                      name = "Rivendell";
                      hide-mountpoints-by-default = true;
                      mountpoints = {
                        "/" = {
                          name = "Root";
                          hide = false;
                        };
                        ${paths.mediaRoot} = {
                          name = "Media";
                          hide = false;
                        };
                      };
                    }
                  ];
                }
                {
                  type = "custom-api";
                  title = "Downloads";
                  title-url = tailnetUrl ports.qbittorrent.tailnet;
                  cache = "30s";
                  # The webui port serves qui, which needs a login.
                  url = "${localUrl ports.qbittorrent.syncApi}/api/v2/torrents/info";
                  parameters = {
                    filter = "downloading";
                    sort = "dlspeed";
                    reverse = true;
                  };
                  template = builtins.readFile ./downloads.html;
                }
                {
                  type = "custom-api";
                  title = "Backups";
                  cache = "5m";
                  url = "${localUrl ports.dashboard.local}/assets/backup.json";
                  template = builtins.readFile ./backups.html;
                }
                {
                  type = "custom-api";
                  title = "Releases";
                  cache = "6h";
                  options.packages = trackedPackages;
                  template = builtins.readFile ./releases.html;
                }
              ];
            }
            {
              size = "full";
              widgets = [
                {
                  type = "search";
                  search-engine = "duckduckgo";
                }
                {
                  type = "monitor";
                  title = "Apps";
                  cache = "1m";
                  sites = [
                    {
                      title = "CalCo";
                      url = tailnetUrl ports.calco.tailnet;
                      check-url = "${localUrl ports.calco.local}/api/health";
                      icon = "/assets/calco.svg";
                    }
                    {
                      title = "StretchCo";
                      url = tailnetUrl ports.stretchco.tailnet;
                      check-url = "${localUrl ports.stretchco.local}/api/health";
                      icon = "/assets/stretchco.svg";
                    }
                    {
                      title = "Baby Buddy";
                      url = tailnetUrl ports.babybuddy.tailnet;
                      check-url = "${localUrl ports.babybuddy.local}/login/";
                      icon = "/assets/babybuddy.svg";
                    }
                    {
                      title = "Hedger";
                      url = tailnetUrl ports.hedger.tailnet;
                      check-url = "${localUrl ports.hedger.local}/api/v1/health/ready";
                      icon = "/assets/hedger.svg";
                    }
                    {
                      title = "Paisa";
                      url = tailnetUrl ports.paisa.tailnet;
                      check-url = localUrl ports.paisa.local;
                      icon = "/assets/paisa.svg";
                    }
                    {
                      title = "Home Assistant";
                      url = tailnetUrl ports.homeAssistant.tailnet;
                      check-url = localUrl ports.homeAssistant.local;
                      icon = "di:home-assistant";
                    }
                    {
                      title = "Pi-hole";
                      url = tailnetUrl ports.pihole.tailnet;
                      check-url = localUrl ports.pihole.local;
                      icon = "di:pi-hole";
                    }
                    {
                      title = "Vaultwarden";
                      url = tailnetUrl ports.vaultwarden.tailnet;
                      check-url = "${localUrl ports.vaultwarden.local}/alive";
                      icon = "/assets/vaultwarden.png";
                    }
                  ];
                }
                {
                  type = "monitor";
                  title = "Media";
                  cache = "1m";
                  sites = [
                    {
                      title = "BookOrbit";
                      url = tailnetUrl ports.bookorbit.tailnet;
                      check-url = localUrl ports.bookorbit.local;
                      icon = "/assets/bookorbit.svg";
                    }
                    {
                      title = "Ferrofin";
                      url = tailnetUrl ports.ferrofin.tailnet;
                      check-url = "${localUrl ports.ferrofin.local}/web/";
                      icon = "di:jellyfin";
                    }
                    {
                      title = "Octo";
                      url = tailnetUrl ports.octo.tailnet;
                      check-url = "${localUrl ports.octo.local}/player/";
                      icon = "/assets/octo.png";
                    }
                  ];
                }
                {
                  type = "monitor";
                  title = "Automation";
                  cache = "1m";
                  sites = [
                    {
                      title = "Scryer";
                      url = tailnetUrl ports.scryer.tailnet;
                      check-url = localUrl ports.scryer.local;
                      icon = "${tailnetUrl ports.scryer.tailnet}/favicon.ico";
                    }
                    {
                      title = "Lidarr";
                      url = tailnetUrl ports.lidarr.tailnet;
                      check-url = "${localUrl ports.lidarr.local}/ping";
                      icon = "di:lidarr";
                    }
                    {
                      title = "slskd";
                      # slskd is loopback-only; Octo is its front end.
                      url = "${tailnetUrl ports.octo.tailnet}/admin";
                      check-url = "${localUrl ports.slskd.local}/health";
                      icon = "di:slskd";
                    }
                    {
                      title = "Prowlarr";
                      url = tailnetUrl ports.prowlarr.tailnet;
                      check-url = localUrl ports.prowlarr.local;
                      icon = "di:prowlarr";
                    }
                    {
                      title = "pacekeeper";
                      url = tailnetUrl ports.pacekeeper.tailnet;
                      check-url = "${localUrl ports.pacekeeper.local}/api/v1/healthz";
                      icon = "/assets/pacekeeper.svg";
                    }
                    {
                      title = "qBittorrent";
                      url = tailnetUrl ports.qbittorrent.tailnet;
                      check-url = localUrl ports.qbittorrent.webui;
                      icon = "di:qbittorrent";
                    }
                    {
                      title = "Stremio Debrief";
                      url = "\${STREMIO_DEBRIEF_URL}";
                      check-url = "\${STREMIO_DEBRIEF_MONITOR}";
                      icon = "di:stremio";
                    }
                  ];
                }
                {
                  type = "bookmarks";
                  title = "External Links";
                  groups = [
                    {
                      links = [
                        {
                          title = "TP-Link Modem";
                          url = "http://192.168.0.1";
                          description = "Modem administration";
                          icon = "mdi:router-wireless";
                        }
                        {
                          title = "Native TV";
                          url = "http://192.168.0.135:8080/";
                          description = "Native TV dashboard";
                          icon = "mdi:television";
                        }
                        {
                          title = "Tailscale";
                          url = "https://console.tailscale.com/admin/machines";
                          description = "Tailnet devices and administration";
                          icon = "di:tailscale";
                        }
                      ];
                    }
                  ];
                }
              ];
            }
          ];
        }
      ];
    };
  };

  # Start after the addon has written the current tokenized URL.
  systemd.services.glance = {
    wants = [ "stremio-debrief.service" ];
    after = [ "stremio-debrief.service" ];
    # Fallbacks so Glance still starts before the env file exists.
    environment = {
      STREMIO_DEBRIEF_URL = tailnetUrl ports.stremioDebrief.tailnet;
      STREMIO_DEBRIEF_MONITOR = localUrl ports.stremioDebrief.local;
    };
  };
}
