{ lib, ... }:
let
  defaults = {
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

    babybuddy = {
      local = 3013;
      tailnet = 9486;
    };

    hedger = {
      local = 5001;
      nginx = 8083;
      tailnet = 9450;
    };

    paisa = {
      local = 5101;
      tailnet = 9460;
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

  mkDefaults = lib.mapAttrs (_: lib.mapAttrs (_: port: lib.mkDefault port));
in
{
  options.homelab.services = lib.mkOption {
    type = lib.types.attrsOf (lib.types.attrsOf lib.types.port);
    default = { };
    description = "Central port registry for homelab services.";
  };

  config.homelab.services = mkDefaults defaults;
}
