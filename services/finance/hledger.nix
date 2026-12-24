{
  homelab,
  lib,
  pkgs,
  ...
}:

let
  ports = homelab.services;
  dataDir = "/srv/hledger";
  journalsDir = "${dataDir}/journals";
  pricesDir = "${dataDir}/prices";
  paisaDir = "${dataDir}/paisa";
  hedgerDir = "${dataDir}/hedger";

  mkLedger = name: label: {
    inherit label;
    journalPath = "${journalsDir}/main-${name}.journal";
    configPath = "${hedgerDir}/hedger-${name}.yaml";
  };
in
{
  services = {
    hedger = {
      openFirewall = false;
      instances.mine = {
        enable = true;
        hostName = "mine.hedger.internal";
        port = ports.hedger.local;
        defaultLedger = null;
        supplementaryGroups = [ "hledger" ];
        ledgers = lib.mapAttrs mkLedger {
          mine = "Mine";
          wife = "Wife";
          combined = "Combined";
        };
      };
    };

    nginx.defaultListen = [
      {
        addr = "127.0.0.1";
        port = ports.hedger.nginx;
      }
    ];
  };

  environment.systemPackages = [
    pkgs.hledger
    pkgs.paisa
  ];

  users = {
    groups.hledger = { };
    users = {
      hledger = {
        isSystemUser = true;
        group = "hledger";
        home = dataDir;
        useDefaultShell = true;
      };

      nixypanda.extraGroups = [ "hledger" ];
    };
  };

  systemd = {
    services.paisa-mine = {
      description = "Paisa web UI for mine";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ];
      path = [ pkgs.hledger ];

      serviceConfig = {
        ExecStart = "${pkgs.paisa}/bin/paisa --config ${paisaDir}/paisa-mine.yaml serve --port ${toString ports.paisa.local}";
        Restart = "always";
        WorkingDirectory = paisaDir;
        User = "nixypanda";
        Group = "hledger";
        PrivateTmp = true;
        NoNewPrivileges = true;
        IPAddressDeny = "any";
        IPAddressAllow = [
          "127.0.0.0/8"
          "::1"
        ];
      };
    };

    tmpfiles.rules = [
      "d ${dataDir} 2775 hledger hledger - -"
      "d ${journalsDir} 2775 hledger hledger - -"
      "d ${journalsDir}/years 2775 hledger hledger - -"
      "d ${pricesDir} 2775 hledger hledger - -"
      "d ${paisaDir} 2775 nixypanda hledger - -"
      "d ${hedgerDir} 2775 nixypanda hledger - -"
    ];
  };
}
