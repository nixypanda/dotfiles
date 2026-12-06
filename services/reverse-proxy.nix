{
  config,
  homelab,
  onepacerr-ui,
  pkgs,
  ...
}:

let
  inherit (homelab) tailnetHost tailnetUrl;
  inherit (homelab) finance services;
  system = pkgs.stdenv.hostPlatform.system;

  calcoWebRoot = "${config.services.calco.frontendPackage}/share/calco/web";
  onepacerrWebRoot = "${onepacerr-ui.packages.${system}.frontend}/share/onepacerr-ui";
  # Hedger's upstream service worker intercepts navigations, which prevents
  # browsers from showing Caddy's HTTP Basic Auth challenge. Keep registration
  # working, but do not intercept requests while the app is behind Basic Auth.
  hedgerServiceWorker = pkgs.writeTextDir "sw.js" ''
    self.addEventListener("install", () => self.skipWaiting());
    self.addEventListener("activate", (event) => event.waitUntil(self.clients.claim()));
  '';
  financeAuthDir = "/var/lib/finance-auth";
  financeAuthFile = "${financeAuthDir}/caddy";

  proxy = port: ''
    reverse_proxy 127.0.0.1:${toString port}
  '';

  staticFiles = root: matcher: cacheControl: ''
    handle ${matcher} {
      root * ${root}
      header Cache-Control "${cacheControl}"
      file_server
    }
  '';

  singlePageApp = root: ''
    handle {
      root * ${root}
      header Cache-Control "no-cache"
      try_files {path} /index.html
      file_server
    }
  '';

  hedgerProxy = hostName: ''
    import ${financeAuthFile}
    handle /sw.js {
      root * ${hedgerServiceWorker}
      header Content-Type application/javascript
      header Cache-Control "no-cache"
      file_server
    }
    handle {
      reverse_proxy 127.0.0.1:${toString services.hedger.local} {
        header_up Host ${hostName}
      }
    }
  '';

  proxiedHosts = {
    "${tailnetHost}".extraConfig = proxy services.homepage.local;
    "${tailnetUrl services.bazarr.tailnet}".extraConfig = proxy services.bazarr.local;
    "${tailnetUrl services.jellyfin.tailnet}".extraConfig = proxy services.jellyfin.local;
    "${tailnetUrl services.soulsync.tailnet}".extraConfig = proxy services.soulsync.local;
    "${tailnetUrl services.homeAssistant.tailnet}".extraConfig = proxy services.homeAssistant.local;
    "${tailnetUrl services.seerr.tailnet}".extraConfig = proxy services.seerr.local;
    "${tailnetUrl services.qbittorrent.tailnet}".extraConfig = proxy services.qbittorrent.webui;
    "${tailnetUrl services.radarr.tailnet}".extraConfig = proxy services.radarr.local;
    "${tailnetUrl services.prowlarr.tailnet}".extraConfig = proxy services.prowlarr.local;
    "${tailnetUrl services.pihole.tailnet}".extraConfig = proxy services.pihole.local;
    "${tailnetUrl services.sonarr.tailnet}".extraConfig = proxy services.sonarr.local;
    "${tailnetUrl services.bookorbit.tailnet}".extraConfig = proxy services.bookorbit.local;
    "${tailnetUrl services.stremioLocalDebrid.tailnet}".extraConfig =
      proxy services.stremioLocalDebrid.local;
  };

  financeHosts = {
    "${tailnetUrl finance.mine.hedgerTailnet}".extraConfig =
      hedgerProxy config.services.hedger.instances.mine.hostName;

    "${tailnetUrl finance.mine.paisaTailnet}".extraConfig = ''
      import ${financeAuthFile}
      reverse_proxy 127.0.0.1:${toString finance.mine.paisa}
    '';
  };

  calcoHost = {
    "${tailnetUrl services.calco.tailnet}".extraConfig = ''
      handle /api* {
        reverse_proxy 127.0.0.1:${toString services.calco.local}
      }
      ${staticFiles calcoWebRoot "/assets/*" "public, max-age=31536000, immutable"}
      ${staticFiles calcoWebRoot "/version.json" "no-store"}
      ${staticFiles calcoWebRoot "/site.webmanifest" "no-cache"}
      ${staticFiles calcoWebRoot "/index.html" "no-cache"}
      ${singlePageApp calcoWebRoot}
    '';
  };

  onepacerrHost = {
    "${tailnetUrl services.onepacerr.tailnet}".extraConfig = ''
      handle /api/* {
        uri replace /api/ /api/v1/
        reverse_proxy 127.0.0.1:${toString services.onepacerr.local}
      }
      ${staticFiles onepacerrWebRoot "/assets/*" "public, max-age=31536000, immutable"}
      ${singlePageApp onepacerrWebRoot}
    '';
  };
in
{
  # Let Caddy fetch this node's certificate from the local tailscaled.
  services.tailscale.permitCertUid = "caddy";

  services.caddy = {
    enable = true;
    openFirewall = false;
    # Tailnet-facing ports are stable aliases for services listening on local
    # ports, which keeps the services bound to localhost while exposing HTTPS.
    virtualHosts = proxiedHosts // financeHosts // calcoHost // onepacerrHost;
  };

  systemd = {
    services = {
      caddy = {
        # Caddy obtains its certificate from tailscaled, but needs the generated
        # Basic Auth file for the finance hosts.
        after = [ "finance-auth.service" ];
        requires = [ "finance-auth.service" ];
      };

      finance-auth = {
        description = "Generate Caddy login for Hedger and Paisa";
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          Group = "caddy";
          StateDirectory = "finance-auth";
          StateDirectoryMode = "0750";
          UMask = "0027";
        };
        script = ''
          password_file=${financeAuthDir}/password
          if [ ! -s "$password_file" ]; then
            umask 077
            ${pkgs.openssl}/bin/openssl rand -base64 36 > "$password_file"
          fi
          chmod 0600 "$password_file"

          hash=$(${pkgs.caddy}/bin/caddy hash-password --plaintext "$(cat "$password_file")")
          config_file=$(mktemp ${financeAuthDir}/caddy.XXXXXX)
          printf 'basic_auth {\n  finance %s\n}\n' "$hash" > "$config_file"
          chmod 0640 "$config_file"
          mv -f "$config_file" ${financeAuthFile}
        '';
      };
    };
  };
}
