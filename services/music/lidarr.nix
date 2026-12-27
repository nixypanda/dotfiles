{
  config,
  homelab,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (import ../shared/lib.nix { inherit lib; }) mkBackgroundLimits;
  inherit (homelab) localUrl;
  ports = config.homelab.services;

  # Lidarr keeps these in its database, so set them through its API.
  setup = pkgs.writeShellApplication {
    name = "octo-lidarr-setup";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.curl
      pkgs.jq
    ];
    text = ''
      key=$(cat ${config.nixarr.stateDir}/secrets/lidarr.api-key)

      api() {
        method=$1
        path=$2
        shift 2
        # A file rather than an argument, which other processes could read.
        curl --fail-with-body --silent --show-error --max-time 30 \
          --request "$method" --header @<(printf 'X-Api-Key: %s\n' "$key") \
          --header 'Content-Type: application/json' \
          "$@" "${localUrl ports.lidarr.local}/api/v1/$path"
      }

      profile() {
        api GET "$1" | jq --exit-status --arg name "$2" '.[] | select(.name == $name) | .id'
      }

      quality=$(profile qualityprofile Lossless)
      metadata=$(profile metadataprofile Standard)

      # Copying instead of hardlinking keeps Octo's tag edits out of files that
      # are still seeding. Octo does the renaming and tagging.
      api GET config/mediamanagement | jq '.copyUsingHardlinks = false' |
        api PUT config/mediamanagement --data @- > /dev/null
      api GET config/naming | jq '.renameTracks = false' |
        api PUT config/naming --data @- > /dev/null
      api GET config/metadataprovider | jq '.writeAudioTags = "no" | .scrubAudioTags = false' |
        api PUT config/metadataprovider --data @- > /dev/null

      # Lidarr adopts artists it finds in the root folder; monitoring none of
      # them stops it from downloading their back catalogues.
      if ! api GET rootfolder | jq --exit-status --arg path ${paths.library.octo} \
        'any(.[]; (.path | rtrimstr("/")) == $path)' > /dev/null; then
        jq --null-input --arg path ${paths.library.octo} \
          --argjson quality "$quality" --argjson metadata "$metadata" '{
            name: "Octo",
            path: $path,
            defaultQualityProfileId: $quality,
            defaultMetadataProfileId: $metadata,
            defaultMonitorOption: "none",
            defaultNewItemMonitorOption: "none",
            defaultTags: []
          }' | api POST rootfolder --data @- > /dev/null
      fi

      # qBittorrent asks for no login from localhost.
      if ! api GET downloadclient |
        jq --exit-status 'any(.[]; .implementation == "QBittorrent")' > /dev/null; then
        api GET downloadclient/schema |
          jq '.[] | select(.implementation == "QBittorrent")
            | .name = "qBittorrent" | .enable = true
            | .fields |= map(
                if .name == "host" then .value = "127.0.0.1"
                elif .name == "port" then .value = ${toString ports.qbittorrent.syncApi}
                elif .name == "musicCategory" then .value = "lidarr"
                else . end)' |
          api POST downloadclient --data @- > /dev/null
      fi

      umask 0077
      printf 'Lidarr__ApiKey=%s\nLidarr__QualityProfileId=%s\nLidarr__MetadataProfileId=%s\n' \
        "$key" "$quality" "$metadata" > "$RUNTIME_DIRECTORY/lidarr.env"
    '';
  };
in
{
  homelab.mediaServices = [ "lidarr" ];

  nixarr = {
    lidarr = {
      enable = true;
      port = ports.lidarr.local;
      # Not nixarr's default, which still holds a database from an earlier
      # Lidarr that monitored its own artists.
      stateDir = paths.state.lidarr;
    };
    prowlarr.settings-sync.lidarr.enable = true;
  };

  services.lidarr.settings = {
    # As for Prowlarr: only Caddy on the tailnet reaches it.
    auth.required = "DisabledForLocalAddresses";
    log.analyticsEnabled = false;
    server.bindaddress = "127.0.0.1";
    update = {
      automatically = false;
      mechanism = "external";
    };
  };

  systemd.services.lidarr.serviceConfig = mkBackgroundLimits {
    memoryHigh = "1536M";
    memoryMax = "2G";
    slice = "background.slice";
  };

  systemd.services.octo-lidarr-setup = {
    description = "Connect Lidarr to Octo's library and qBittorrent";
    # Octo waits for this unit, so give up rather than hold it back forever.
    startLimitBurst = 4;
    startLimitIntervalSec = 600;
    wants = [ "qbittorrent.service" ];
    requires = [ "lidarr-api.service" ];
    after = [
      "lidarr-api.service"
      "qbittorrent.service"
    ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStart = "${setup}/bin/octo-lidarr-setup";
      DynamicUser = true;
      SupplementaryGroups = [ "lidarr-api" ];
      RuntimeDirectory = "octo-lidarr";
      RuntimeDirectoryMode = "0700";
      Restart = "on-failure";
      RestartSec = 15;
    };
  };
}
