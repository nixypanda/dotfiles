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
    dashboard = {
      local = 8082;
    };

    homeAssistant = {
      local = 8123;
      tailnet = 9477;
    };

    ferrofin = {
      local = 8096;
      tailnet = 9443;
    };

    qbittorrent = {
      webui = 8080;
      syncApi = 8085;
      peer = 58181;
      tailnet = 9445;
    };

    rex = {
      tailnet = 7297;
    };

    prowlarr = {
      local = 9696;
      tailnet = 9447;
    };

    pihole = {
      local = 8081;
      tailnet = 9448;
    };

    scryer = {
      local = 8686;
      tailnet = 9471;
    };

    pacekeeper = {
      local = 3011;
      tailnet = 9470;
    };

    calco = {
      local = 3002;
      tailnet = 9464;
    };

    stretchco = {
      local = 3012;
      tailnet = 9482;
    };

    hedger = {
      local = 8083;
    };

    bookorbit = {
      local = 3000;
      tailnet = 9478;
    };

    stremioDebrief = {
      local = 7811;
      tailnet = 9479;
      peer = 4240;
    };

    navidrome = {
      local = 4533;
      tailnet = 9480;
    };

    octo = {
      local = 5274;
      ytDlpShim = 5275;
      sonic = 5276;
      tailnet = 9484;
    };

    lidarr = {
      local = 8687;
      tailnet = 9485;
    };

    vaultwarden = {
      local = 8222;
      tailnet = 9483;
    };

    slskd = {
      local = 5030;
      peer = 50300;
    };
  };

  finance = {
    mine = {
      hedger = 5001;
      hedgerTailnet = 9450;
      paisa = 5101;
      paisaTailnet = 9460;
    };
  };
}
