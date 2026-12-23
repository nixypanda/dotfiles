{
  config,
  homelab,
  paths,
  pkgs,
  ...
}:
let
  inherit (homelab)
    finance
    localUrl
    services
    tailnetUrl
    ;

  # Static files served by Glance under /assets/.
  assets = pkgs.runCommand "glance-assets" { } ''
    mkdir -p $out
    cp ${pkgs.paisa.src}/brand/logo.svg $out/paisa.svg
    cp ${pkgs.bookorbit}/lib/bookorbit/public/pwa-icon-source.svg $out/bookorbit.svg
    cp ${config.services.calco.frontendPackage}/share/calco/web/favicon.svg $out/calco.svg
    cp ${config.services.stretchco.frontendPackage}/share/stretchco/web/favicon.svg $out/stretchco.svg
    cp ${config.services.hedger.frontendPackage}/share/hedger/icon.svg $out/hedger.svg
    cp ${pkgs.soulbeet.src}/ui/assets/logo.svg $out/soulbeet.svg
    cp ${pkgs.vaultwarden.webvault}/share/vaultwarden/vault/images/android-chrome-192x192.png $out/vaultwarden.png
    cp ${./pacekeeper.svg} $out/pacekeeper.svg
    cp ${./theme-sync.js} $out/theme-sync.js
    ln -s ${paths.backupStatus} $out/backup.json
  '';

  # Cache-bust the asset URL when theme-sync.js changes.
  themeSyncVersion = builtins.substring 0 12 (builtins.hashFile "sha256" ./theme-sync.js);

  site =
    {
      title,
      url,
      check-url,
      icon,
    }:
    {
      inherit
        title
        url
        check-url
        icon
        ;
    };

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
    # Pinned to a commit rather than a tag. Listing releases, unlike
    # releases/latest, includes prereleases.
    (
      release "terry90/soulbeet" pkgs.soulbeet pkgs.soulbeet.src.rev
      // {
        version = builtins.substring 0 7 pkgs.soulbeet.src.rev;
        installed = "commits/${pkgs.soulbeet.src.rev}";
        latest = "releases?per_page=1";
      }
    )
    (release "bookorbit/bookorbit" pkgs.bookorbit pkgs.bookorbit.src.tag)
    (release "ananthakumaran/paisa" pkgs.paisa pkgs.paisa.src.tag)
    (release "slskd/slskd" pkgs.slskd pkgs.slskd.src.tag)
    (release "anomalyco/opencode" pkgs.opencode "v${pkgs.opencode.version}")
    (release "juev/hledger-lsp" pkgs.hledger-lsp pkgs.hledger-lsp.src.tag)
  ];
in
{
  services.glance = {
    enable = true;
    # The Stremio link comes from the env file written by
    # stremio-debrief, so its token never enters the Nix store.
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
                  # The webui port serves qui, which needs a login; qBittorrent
                  # itself skips authentication for loopback clients.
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
                    (site {
                      title = "CalCo";
                      url = tailnetUrl services.calco.tailnet;
                      check-url = "${localUrl services.calco.local}/api/health";
                      icon = "/assets/calco.svg";
                    })
                    (site {
                      title = "StretchCo";
                      url = tailnetUrl services.stretchco.tailnet;
                      check-url = "${localUrl services.stretchco.local}/api/health";
                      icon = "/assets/stretchco.svg";
                    })
                    (site {
                      title = "Hedger";
                      url = tailnetUrl finance.mine.hedgerTailnet;
                      check-url = "${localUrl finance.mine.hedger}/api/v1/health/ready";
                      icon = "/assets/hedger.svg";
                    })
                    (site {
                      title = "Paisa";
                      url = tailnetUrl finance.mine.paisaTailnet;
                      check-url = localUrl finance.mine.paisa;
                      icon = "/assets/paisa.svg";
                    })
                    (site {
                      title = "Home Assistant";
                      url = tailnetUrl services.homeAssistant.tailnet;
                      check-url = localUrl services.homeAssistant.local;
                      icon = "di:home-assistant";
                    })
                    (site {
                      title = "Pi-hole";
                      url = tailnetUrl services.pihole.tailnet;
                      check-url = localUrl services.pihole.local;
                      icon = "di:pi-hole";
                    })
                    (site {
                      title = "Vaultwarden";
                      url = tailnetUrl services.vaultwarden.tailnet;
                      check-url = "${localUrl services.vaultwarden.local}/alive";
                      icon = "/assets/vaultwarden.png";
                    })
                  ];
                }
                {
                  type = "monitor";
                  title = "Media";
                  cache = "1m";
                  sites = [
                    (site {
                      title = "BookOrbit";
                      url = tailnetUrl services.bookorbit.tailnet;
                      check-url = localUrl services.bookorbit.local;
                      icon = "/assets/bookorbit.svg";
                    })
                    (site {
                      title = "Ferrofin";
                      url = tailnetUrl services.ferrofin.tailnet;
                      check-url = "${localUrl services.ferrofin.local}/web/";
                      icon = "di:jellyfin";
                    })
                    (site {
                      title = "Navidrome";
                      url = tailnetUrl services.navidrome.tailnet;
                      check-url = "${localUrl services.navidrome.local}/ping";
                      icon = "di:navidrome";
                    })
                  ];
                }
                {
                  type = "monitor";
                  title = "Automation";
                  cache = "1m";
                  sites = [
                    (site {
                      title = "Scryer";
                      url = tailnetUrl services.scryer.tailnet;
                      check-url = localUrl services.scryer.local;
                      icon = "${tailnetUrl services.scryer.tailnet}/favicon.ico";
                    })
                    (site {
                      title = "Soulbeet";
                      url = tailnetUrl services.soulbeet.tailnet;
                      check-url = "${localUrl services.soulbeet.local}/healthz";
                      icon = "/assets/soulbeet.svg";
                    })
                    (site {
                      title = "slskd";
                      # slskd is loopback-only; Soulbeet is its front end.
                      url = tailnetUrl services.soulbeet.tailnet;
                      check-url = "${localUrl services.slskd.local}/health";
                      icon = "di:slskd";
                    })
                    (site {
                      title = "Prowlarr";
                      url = tailnetUrl services.prowlarr.tailnet;
                      check-url = localUrl services.prowlarr.local;
                      icon = "di:prowlarr";
                    })
                    (site {
                      title = "pacekeeper";
                      url = tailnetUrl services.pacekeeper.tailnet;
                      check-url = "${localUrl services.pacekeeper.local}/api/v1/healthz";
                      icon = "/assets/pacekeeper.svg";
                    })
                    (site {
                      title = "qBittorrent";
                      url = tailnetUrl services.qbittorrent.tailnet;
                      check-url = localUrl services.qbittorrent.webui;
                      icon = "di:qbittorrent";
                    })
                    (site {
                      title = "Stremio Debrief";
                      url = "\${STREMIO_DEBRIEF_URL}";
                      check-url = "\${STREMIO_DEBRIEF_MONITOR}";
                      icon = "di:stremio";
                    })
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

  # The dashboard link comes from a runtime-generated environment file, so
  # start it after the addon has written the current tokenized URL.
  systemd.services.glance = {
    wants = [ "stremio-debrief.service" ];
    after = [ "stremio-debrief.service" ];
    # Fallbacks so Glance still starts (Stremio shown as down) when the env
    # file has not been written yet; values from the env file override these.
    environment = {
      STREMIO_DEBRIEF_URL = tailnetUrl services.stremioDebrief.tailnet;
      STREMIO_DEBRIEF_MONITOR = localUrl services.stremioDebrief.local;
    };
  };
}
