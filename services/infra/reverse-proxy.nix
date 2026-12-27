{
  config,
  homelab,
  pkgs,
  ...
}:

let
  inherit (homelab) tailnetHost tailnetUrl;
  ports = config.homelab.services;

  calcoWebRoot = "${config.services.calco.frontendPackage}/share/calco/web";
  stretchcoWebRoot = "${config.services.stretchco.frontendPackage}/share/stretchco/web";
  # Hedger's service worker intercepts navigations, which stops browsers from showing
  # the Basic Auth challenge.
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
      reverse_proxy 127.0.0.1:${toString ports.hedger.nginx} {
        header_up Host ${hostName}
      }
    }
  '';

  proxiedHosts = {
    "${tailnetHost}".extraConfig = proxy ports.dashboard.local;
    "${tailnetUrl ports.ferrofin.tailnet}".extraConfig = proxy ports.ferrofin.local;
    "${tailnetUrl ports.octo.tailnet}".extraConfig = proxy ports.octo.local;
    "${tailnetUrl ports.lidarr.tailnet}".extraConfig = proxy ports.lidarr.local;
    "${tailnetUrl ports.homeAssistant.tailnet}".extraConfig = proxy ports.homeAssistant.local;
    "${tailnetUrl ports.qbittorrent.tailnet}".extraConfig = proxy ports.qbittorrent.webui;
    "${tailnetUrl ports.prowlarr.tailnet}".extraConfig = proxy ports.prowlarr.local;
    "${tailnetUrl ports.pihole.tailnet}".extraConfig = proxy ports.pihole.local;
    "${tailnetUrl ports.scryer.tailnet}".extraConfig = proxy ports.scryer.local;
    "${tailnetUrl ports.bookorbit.tailnet}".extraConfig = proxy ports.bookorbit.local;
    "${tailnetUrl ports.pacekeeper.tailnet}".extraConfig = proxy ports.pacekeeper.local;
    "${tailnetUrl ports.stremioDebrief.tailnet}".extraConfig = proxy ports.stremioDebrief.local;
    # Baby Buddy leaves serving uploaded photos to the web server.
    "${tailnetUrl ports.babybuddy.tailnet}".extraConfig = ''
      handle_path /media/* {
        root * /var/lib/babybuddy/media
        header X-Content-Type-Options nosniff
        file_server
      }
      handle {
        reverse_proxy 127.0.0.1:${toString ports.babybuddy.local}
      }
    '';
    # Vaultwarden rate-limits logins by client IP, which it reads from X-Real-IP.
    "${tailnetUrl ports.vaultwarden.tailnet}".extraConfig = ''
      reverse_proxy 127.0.0.1:${toString ports.vaultwarden.local} {
        header_up X-Real-IP {remote_host}
      }
    '';
  };

  financeHosts = {
    "${tailnetUrl ports.hedger.tailnet}".extraConfig =
      hedgerProxy config.services.hedger.instances.mine.hostName;

    "${tailnetUrl ports.paisa.tailnet}".extraConfig = ''
      import ${financeAuthFile}
      reverse_proxy 127.0.0.1:${toString ports.paisa.local}
    '';
  };

  calcoHost = {
    "${tailnetUrl ports.calco.tailnet}".extraConfig = ''
      handle /api* {
        reverse_proxy 127.0.0.1:${toString ports.calco.local}
      }
      ${staticFiles calcoWebRoot "/assets/*" "public, max-age=31536000, immutable"}
      ${staticFiles calcoWebRoot "/version.json" "no-store"}
      ${staticFiles calcoWebRoot "/site.webmanifest" "no-cache"}
      ${staticFiles calcoWebRoot "/index.html" "no-cache"}
      ${singlePageApp calcoWebRoot}
    '';
  };

  stretchcoHost = {
    "${tailnetUrl ports.stretchco.tailnet}".extraConfig = ''
      handle /api/* {
        reverse_proxy 127.0.0.1:${toString ports.stretchco.local}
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
    virtualHosts = proxiedHosts // financeHosts // calcoHost // stretchcoHost;
  };

  systemd = {
    services = {
      caddy = {
        # Needs the generated Basic Auth file for the finance hosts.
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
