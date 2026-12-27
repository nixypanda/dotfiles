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
    services
    tailnetUrl
    ;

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
        port = services.dashboard.local;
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
                  title-url = tailnetUrl services.qbittorrent.tailnet;
                  cache = "30s";
                  # The webui port serves qui, which needs a login.
                  url = "${localUrl services.qbittorrent.syncApi}/api/v2/torrents/info";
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
                  url = "${localUrl services.dashboard.local}/assets/backup.json";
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
                      url = tailnetUrl services.calco.tailnet;
                      check-url = "${localUrl services.calco.local}/api/health";
                      icon = "/assets/calco.svg";
                    }
                    {
                      title = "StretchCo";
                      url = tailnetUrl services.stretchco.tailnet;
                      check-url = "${localUrl services.stretchco.local}/api/health";
                      icon = "/assets/stretchco.svg";
                    }
                    {
                      title = "Baby Buddy";
                      url = tailnetUrl services.babybuddy.tailnet;
                      check-url = "${localUrl services.babybuddy.local}/login/";
                      icon = "/assets/babybuddy.svg";
                    }
                    {
                      title = "Hedger";
                      url = tailnetUrl services.hedger.tailnet;
                      check-url = "${localUrl services.hedger.local}/api/v1/health/ready";
                      icon = "/assets/hedger.svg";
                    }
                    {
                      title = "Paisa";
                      url = tailnetUrl services.paisa.tailnet;
                      check-url = localUrl services.paisa.local;
                      icon = "/assets/paisa.svg";
                    }
                    {
                      title = "Home Assistant";
                      url = tailnetUrl services.homeAssistant.tailnet;
                      check-url = localUrl services.homeAssistant.local;
                      icon = "di:home-assistant";
                    }
                    {
                      title = "Pi-hole";
                      url = tailnetUrl services.pihole.tailnet;
                      check-url = localUrl services.pihole.local;
                      icon = "di:pi-hole";
                    }
                    {
                      title = "Vaultwarden";
                      url = tailnetUrl services.vaultwarden.tailnet;
                      check-url = "${localUrl services.vaultwarden.local}/alive";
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
                      url = tailnetUrl services.bookorbit.tailnet;
                      check-url = localUrl services.bookorbit.local;
                      icon = "/assets/bookorbit.svg";
                    }
                    {
                      title = "Ferrofin";
                      url = tailnetUrl services.ferrofin.tailnet;
                      check-url = "${localUrl services.ferrofin.local}/web/";
                      icon = "di:jellyfin";
                    }
                    {
                      title = "Octo";
                      url = tailnetUrl services.octo.tailnet;
                      check-url = "${localUrl services.octo.local}/player/";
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
                      url = tailnetUrl services.scryer.tailnet;
                      check-url = localUrl services.scryer.local;
                      icon = "${tailnetUrl services.scryer.tailnet}/favicon.ico";
                    }
                    {
                      title = "Lidarr";
                      url = tailnetUrl services.lidarr.tailnet;
                      check-url = "${localUrl services.lidarr.local}/ping";
                      icon = "di:lidarr";
                    }
                    {
                      title = "slskd";
                      # slskd is loopback-only; Octo is its front end.
                      url = "${tailnetUrl services.octo.tailnet}/admin";
                      check-url = "${localUrl services.slskd.local}/health";
                      icon = "di:slskd";
                    }
                    {
                      title = "Prowlarr";
                      url = tailnetUrl services.prowlarr.tailnet;
                      check-url = localUrl services.prowlarr.local;
                      icon = "di:prowlarr";
                    }
                    {
                      title = "pacekeeper";
                      url = tailnetUrl services.pacekeeper.tailnet;
                      check-url = "${localUrl services.pacekeeper.local}/api/v1/healthz";
                      icon = "/assets/pacekeeper.svg";
                    }
                    {
                      title = "qBittorrent";
                      url = tailnetUrl services.qbittorrent.tailnet;
                      check-url = localUrl services.qbittorrent.webui;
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
      STREMIO_DEBRIEF_URL = tailnetUrl services.stremioDebrief.tailnet;
      STREMIO_DEBRIEF_MONITOR = localUrl services.stremioDebrief.local;
    };
  };
}
