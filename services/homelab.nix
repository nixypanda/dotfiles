let
  hostName = "srt-n01-rivendell";
  lanAddress = "192.168.1.76";
  tailnetAddress = "100.127.3.54";
  tailnetHost = "${hostName}.taila65e7f.ts.net";
in
{
  inherit
    hostName
    lanAddress
    tailnetAddress
    tailnetHost
    ;

  # Build the tailnet/local URLs from the ports below so callers do not
  # re-implement the string formatting.
  tailnetUrl = port: "https://${tailnetHost}:${toString port}";
  localUrl = port: "http://127.0.0.1:${toString port}";

  firewall = {
    ssh = 22;
  };

  services = {
    bazarr = {
      local = 6767;
      tailnet = 9470;
    };

    homepage = {
      local = 8082;
    };

    homeAssistant = {
      local = 8123;
      tailnet = 9477;
    };

    jellyfin = {
      local = 8096;
      tailnet = 9443;
    };

    seerr = {
      local = 5055;
      tailnet = 9444;
    };

    qbittorrent = {
      webui = 8080;
      syncApi = 8085;
      peer = 58181;
      tailnet = 9445;
    };

    radarr = {
      local = 7878;
      tailnet = 9446;
    };

    rex = {
      tailnet = 7297;
    };

    prowlarr = {
      local = 9696;
      tailnet = 9447;
    };

    pihole = {
      web = 8081;
      tailnet = 9448;
    };

    sonarr = {
      local = 8989;
      tailnet = 9449;
    };

    onepacerr = {
      local = 3010;
      tailnet = 9469;
    };

    calco = {
      local = 3002;
      tailnet = 9464;
    };

    hedger = {
      local = 8083;
    };

    bookorbit = {
      local = 3000;
      tailnet = 9478;
    };

    stremioLocalDebrid = {
      local = 7810;
      tailnet = 9474;
    };

    soulsync = {
      local = 8008;
      tailnet = 9476;
    };
  };

  finance = {
    mine = {
      hedger = 5001;
      hedgerTailnet = 9450;
      paisa = 5101;
      paisaTailnet = 9460;
    };

    wife = {
      paisa = 5102;
      paisaTailnet = 9461;
    };

    combined = {
      paisa = 5103;
      paisaTailnet = 9462;
    };
  };
}
