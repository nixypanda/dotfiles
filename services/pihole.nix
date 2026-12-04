{
  homelab,
  pkgs,
  ...
}:

let
  # ABP-style entries (`||domain^`) also block every subdomain, which a plain
  # hostname list cannot do. Keep this scoped to firmware updates and PSN;
  # blocking all of playstation.net would also kill game downloads.
  sonyBlocklistFile = pkgs.writeText "pihole-sony-blocklist.txt" ''
    ||update.playstation.net^
    ||sonyentertainmentnetwork.com^
  '';

  blocklists = [
    {
      url = "https://raw.githubusercontent.com/StevenBlack/hosts/master/hosts";
      description = "StevenBlack unified hosts";
    }

    # Firebog's green/ticked lists: https://firebog.net/
    # Suspicious
    {
      url = "https://raw.githubusercontent.com/PolishFiltersTeam/KADhosts/master/KADhosts.txt";
      description = "PolishFiltersTeam KADhosts";
    }
    {
      url = "https://raw.githubusercontent.com/FadeMind/hosts.extras/master/add.Spam/hosts";
      description = "Fademind's Spammers";
    }
    {
      url = "https://v.firebog.net/hosts/static/w3kbl.txt";
      description = "WaLLy3K's Blacklist";
    }

    # Advertising
    {
      url = "https://adaway.org/hosts.txt";
      description = "AdAway";
    }
    {
      url = "https://v.firebog.net/hosts/AdguardDNS.txt";
      description = "Adguard DNS";
    }
    {
      url = "https://v.firebog.net/hosts/Admiral.txt";
      description = "LanikSJ's Admiral Anti-Adblock";
    }
    {
      url = "https://raw.githubusercontent.com/anudeepND/blacklist/master/adservers.txt";
      description = "Anudeep ND's Blacklist";
    }
    {
      url = "https://v.firebog.net/hosts/Easylist.txt";
      description = "Easylist";
    }
    {
      url = "https://pgl.yoyo.org/adservers/serverlist.php?hostformat=hosts&showintro=0&mimetype=plaintext";
      description = "Peter Lowe's Adservers";
    }
    {
      url = "https://raw.githubusercontent.com/FadeMind/hosts.extras/master/UncheckyAds/hosts";
      description = "Fademind's Unchecky Ads";
    }
    {
      url = "https://raw.githubusercontent.com/bigdargon/hostsVN/master/hosts";
      description = "hostsVN";
    }

    # Tracking & Telemetry
    {
      url = "https://v.firebog.net/hosts/Easyprivacy.txt";
      description = "Easyprivacy";
    }
    {
      url = "https://v.firebog.net/hosts/Prigent-Ads.txt";
      description = "Fabrice Prigent's Ads";
    }
    {
      url = "https://raw.githubusercontent.com/FadeMind/hosts.extras/master/add.2o7Net/hosts";
      description = "Fademind's 2o7 Network Trackers";
    }
    {
      url = "https://raw.githubusercontent.com/crazy-max/WindowsSpyBlocker/master/data/hosts/spy.txt";
      description = "Crazy Max's Microsoft Telemetry";
    }
    {
      url = "https://hostfiles.frogeye.fr/firstparty-trackers-hosts.txt";
      description = "Geoffrey Frogeye's First-Party Trackers";
    }

    # Malicious
    {
      url = "https://raw.githubusercontent.com/DandelionSprout/adfilt/master/Alternate%20versions%20Anti-Malware%20List/AntiMalwareHosts.txt";
      description = "DandelionSprout's Anti Malware Filter";
    }
    {
      url = "https://v.firebog.net/hosts/Prigent-Crypto.txt";
      description = "Fabrice Prigent's Cryptojacking";
    }
    {
      url = "https://raw.githubusercontent.com/FadeMind/hosts.extras/master/add.Risk/hosts";
      description = "Fademind's Risky Hosts";
    }
    {
      url = "https://phishing.army/download/phishing_army_blocklist_extended.txt";
      description = "Phishing Army's Extended Blocklist";
    }
    {
      url = "https://gitlab.com/quidsup/notrack-blocklists/raw/master/notrack-malware.txt";
      description = "Quidsup Malicious";
    }
    {
      url = "https://raw.githubusercontent.com/Spam404/lists/master/main-blacklist.txt";
      description = "Spam404";
    }
    {
      url = "https://raw.githubusercontent.com/AssoEchap/stalkerware-indicators/master/generated/hosts";
      description = "Echap's Stalkerware Indicators";
    }
    {
      url = "https://urlhaus.abuse.ch/downloads/hostfile/";
      description = "URLhaus Malicious URL blocklist";
    }
    {
      url = "https://lists.cyberhost.uk/malware.txt";
      description = "CyberHost.uk Malware Domains";
    }
    {
      url = "file://${sonyBlocklistFile}";
      description = "Sony firmware updates and PSN";
    }
  ];
  allowlistFile = pkgs.writeText "pihole-allowlist.txt" ''
    fc.yahoo.com
  '';
  allowlists = [
    {
      url = "file://${allowlistFile}";
      type = "allow";
      description = "Local allowlist";
    }
  ];
  setupResolvConf = pkgs.writeText "pihole-ftl-setup-resolv.conf" ''
    nameserver 1.1.1.1
    nameserver 9.9.9.9
  '';
in
{
  services = {
    pihole-ftl = {
      enable = true;
      openFirewallDNS = true;
      openFirewallWebserver = true;
      queryLogDeleter.enable = true;
      lists = blocklists ++ allowlists;
      settings = {
        misc.readOnly = false;
        webserver.api.cli_pw = true;
        dns = {
          domainNeeded = true;
          expandHosts = true;
          listeningMode = "ALL";
          upstreams = [
            "1.1.1.1"
            "1.0.0.1"
            "9.9.9.9"
          ];
          hosts = [
            "${homelab.lanAddress} ${homelab.hostName} rivendell"
            "${homelab.lanAddress} jellyfin"
            "${homelab.lanAddress} radarr"
            "${homelab.lanAddress} sonarr"
            "${homelab.lanAddress} prowlarr"
            "${homelab.lanAddress} qbittorrent"
            "${homelab.lanAddress} jellyseerr seerr"
          ];
        };
      };
    };

    pihole-web = {
      enable = true;
      hostName = "pi.hole";
      ports = [ homelab.services.pihole.local ];
    };
  };

  # Pi-hole's nixpkgs module loads services.pihole-ftl.lists through the FTL v6
  # API on startup. Only override the resolver binding so setup traffic does not
  # depend on the local resolver while Pi-hole is being restarted.
  systemd.services.pihole-ftl-setup.serviceConfig.BindReadOnlyPaths = [
    "${setupResolvConf}:/etc/resolv.conf"
  ];
}
