{ homelab, pkgs, ... }:
let
  inherit (homelab) tailnetHost tailnetUrl localUrl;
  inherit (homelab) finance services;

  homepagePkg = pkgs.homepage-dashboard.override {
    enableLocalIcons = true;
  };

  homepageWithPaisa = homepagePkg.overrideAttrs (old: {
    postInstall = (old.postInstall or "") + ''
      cp ${pkgs.paisa.src}/brand/logo.svg $out/share/homepage/public/icons/paisa.svg
    '';
  });
in
{
  services.homepage-dashboard = {
    enable = true;
    package = homepageWithPaisa;
    listenPort = services.homepage.local;
    openFirewall = false;
    environmentFiles = [ "/var/lib/stremio-local-debrid/homepage.env" ];
    allowedHosts = builtins.concatStringsSep "," [
      "localhost:${toString services.homepage.local}"
      "127.0.0.1:${toString services.homepage.local}"
      "${homelab.hostName}:${toString services.homepage.local}"
      "${homelab.tailnetAddress}:${toString services.homepage.local}"
      tailnetHost
      "${tailnetHost}:${toString services.homepage.local}"
    ];

    settings = {
      title = "Rivendell";
      headerStyle = "clean";
      statusStyle = "dot";
      target = "_blank";
      useEqualHeights = true;
      maxGroupColumns = 3;
    };

    # Homepage remembers the theme in localStorage but does not follow later
    # changes to the browser's preferred color scheme on its own.
    customJS = ''
      const colorScheme = window.matchMedia("(prefers-color-scheme: dark)");

      function syncTheme() {
        const theme = colorScheme.matches ? "dark" : "light";
        if (localStorage.getItem("theme-mode") !== theme) {
          localStorage.setItem("theme-mode", theme);
          window.location.reload();
        }
      }

      colorScheme.addEventListener("change", syncTheme);
      syncTheme();
    '';

    widgets = [
      {
        resources = {
          label = "Rivendell";
          cpu = true;
          memory = true;
          disk = "/";
          network = "eno1";
          uptime = true;
          units = "metric";
        };
      }
      {
        search = {
          provider = "duckduckgo";
          target = "_blank";
        };
      }
    ];

    services = [
      {
        Apps = [
          {
            "CalCo" = {
              icon = "${tailnetUrl services.calco.tailnet}/favicon-32x32.png";
              href = tailnetUrl services.calco.tailnet;
              description = "Food and nutrition tracker";
              siteMonitor = "${localUrl services.calco.local}/api/health";
            };
          }
          {
            "Hedger" = {
              icon = "${tailnetUrl finance.mine.hedgerTailnet}/icon.svg";
              href = tailnetUrl finance.mine.hedgerTailnet;
              description = "Ledger dashboard";
              siteMonitor = "${localUrl finance.mine.hedger}/api/v1/health/ready";
            };
          }
          {
            "Paisa" = {
              icon = "/icons/paisa.svg";
              href = tailnetUrl finance.mine.paisaTailnet;
              description = "Mine finance dashboard";
              siteMonitor = localUrl finance.mine.paisa;
            };
          }
          {
            "Home Assistant" = {
              icon = "home-assistant.png";
              href = tailnetUrl services.homeAssistant.tailnet;
              description = "Home automation";
              siteMonitor = localUrl services.homeAssistant.local;
            };
          }
          {
            "Pi-hole" = {
              icon = "pi-hole.png";
              href = tailnetUrl services.pihole.tailnet;
              description = "DNS and ad blocking";
              siteMonitor = localUrl services.pihole.local;
            };
          }
        ];
      }
      {
        Media = [
          {
            BookOrbit = {
              icon = "mdi-book-open-page-variant";
              href = tailnetUrl services.bookorbit.tailnet;
              description = "Books, comics, and audiobooks";
              siteMonitor = localUrl services.bookorbit.local;
            };
          }
          {
            Ferrofin = {
              icon = "jellyfin.png";
              href = tailnetUrl services.ferrofin.tailnet;
              description = "Movies, TV, and anime";
              siteMonitor = "${localUrl services.ferrofin.local}/web/";
            };
          }
          {
            SoulSync = {
              icon = "${tailnetUrl services.soulsync.tailnet}/static/favicon.png";
              href = tailnetUrl services.soulsync.tailnet;
              description = "Music library, playback, and requests";
              siteMonitor = localUrl services.soulsync.local;
            };
          }
        ];
      }
      {
        Automation = [
          {
            Scryer = {
              icon = "mdi-movie-search";
              href = tailnetUrl services.scryer.tailnet;
              description = "Movies and TV automation";
              siteMonitor = localUrl services.scryer.local;
            };
          }
          {
            Prowlarr = {
              icon = "prowlarr.png";
              href = tailnetUrl services.prowlarr.tailnet;
              description = "Indexer management";
              siteMonitor = localUrl services.prowlarr.local;
            };
          }
          {
            OnePacerr = {
              icon = "onepacerr.png";
              href = tailnetUrl services.onepacerr.tailnet;
              description = "One Pace automatic downloader and Ferrofin organizer";
              siteMonitor = "${localUrl services.onepacerr.local}/api/v1/healthz";
            };
          }
          {
            qBittorrent = {
              icon = "qbittorrent.png";
              href = tailnetUrl services.qbittorrent.tailnet;
              description = "Torrent client";
              siteMonitor = localUrl services.qbittorrent.webui;
            };
          }
          {
            "Stremio Local Debrid" = {
              icon = "stremio.png";
              href = "{{HOMEPAGE_VAR_STREMIO_LOCAL_DEBRID_URL}}";
              description = "Torrent cache and download dashboard";
              siteMonitor = "{{HOMEPAGE_VAR_STREMIO_LOCAL_DEBRID_MONITOR}}";
            };
          }
        ];
      }
      {
        "External Links" = [
          {
            "TP-Link Modem" = {
              icon = "mdi-router-wireless";
              href = "http://192.168.0.1";
              description = "Modem administration";
            };
          }
          {
            "Native TV" = {
              icon = "mdi-television";
              href = "http://192.168.0.135:8080/";
              description = "Native TV dashboard";
            };
          }
          {
            Tailscale = {
              icon = "tailscale.png";
              href = "https://console.tailscale.com/admin/machines";
              description = "Tailnet devices and administration";
            };
          }
        ];
      }
    ];
  };

  # The dashboard link comes from a runtime-generated environment file, so
  # start it after the addon has written the current tokenized URL.
  systemd.services.homepage-dashboard = {
    wants = [ "stremio-local-debrid.service" ];
    after = [ "stremio-local-debrid.service" ];
  };
}
