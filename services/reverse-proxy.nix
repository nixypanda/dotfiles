{
  config,
  homelab,
  pkgs,
  ...
}:

let
  inherit (homelab) tailnetHost tailnetUrl;
  inherit (homelab) finance services;

  calcoWebRoot = "${config.services.calco.frontendPackage}/share/calco/web";
  stretchcoWebRoot = "${config.services.stretchco.frontendPackage}/share/stretchco/web";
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
    "${tailnetHost}".extraConfig = proxy services.dashboard.local;
    "${tailnetUrl services.ferrofin.tailnet}".extraConfig = proxy services.ferrofin.local;
    "${tailnetUrl services.navidrome.tailnet}".extraConfig = proxy services.navidrome.local;
    "${tailnetUrl services.octo.tailnet}".extraConfig = proxy services.octo.local;
    "${tailnetUrl services.lidarr.tailnet}".extraConfig = proxy services.lidarr.local;
    "${tailnetUrl services.homeAssistant.tailnet}".extraConfig = proxy services.homeAssistant.local;
    "${tailnetUrl services.qbittorrent.tailnet}".extraConfig = proxy services.qbittorrent.webui;
    "${tailnetUrl services.prowlarr.tailnet}".extraConfig = proxy services.prowlarr.local;
    "${tailnetUrl services.pihole.tailnet}".extraConfig = proxy services.pihole.local;
    "${tailnetUrl services.scryer.tailnet}".extraConfig = proxy services.scryer.local;
    "${tailnetUrl services.bookorbit.tailnet}".extraConfig = proxy services.bookorbit.local;
    "${tailnetUrl services.pacekeeper.tailnet}".extraConfig = proxy services.pacekeeper.local;
    "${tailnetUrl services.stremioDebrief.tailnet}".extraConfig = proxy services.stremioDebrief.local;
    # Vaultwarden rate-limits logins by client IP, which it reads from X-Real-IP.
    "${tailnetUrl services.vaultwarden.tailnet}".extraConfig = ''
      reverse_proxy 127.0.0.1:${toString services.vaultwarden.local} {
        header_up X-Real-IP {remote_host}
      }
    '';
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

  stretchcoHost = {
    "${tailnetUrl services.stretchco.tailnet}".extraConfig = ''
      handle /api/* {
        reverse_proxy 127.0.0.1:${toString services.stretchco.local}
      }
      ${staticFiles stretchcoWebRoot "/assets/*" "public, max-age=31536000, immutable"}
      ${singlePageApp stretchcoWebRoot}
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
    virtualHosts = proxiedHosts // financeHosts // calcoHost // stretchcoHost;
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
