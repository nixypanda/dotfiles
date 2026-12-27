{
  config,
  lib,
  paths,
  pkgs,
  ...
}:

let
  inherit (import ../shared/lib.nix { inherit lib; }) mkBackgroundLimits;
  stateDir = paths.state.homeAssistant;
  port = config.homelab.services.homeAssistant.local;
in
{
  homelab.backups.homeAssistant = {
    label = "Home Assistant";
    order = 70;
    paths = [ stateDir ];
    exclude = [
      "${stateDir}/*.db*"
      "${stateDir}/*.log*"
      "${stateDir}/.cache"
      "${stateDir}/deps"
      "${stateDir}/tts"
    ];
  };

  services.home-assistant = {
    enable = true;
    configDir = stateDir;

    # The included files persist in the config directory and are editable in the UI.
    config = {
      default_config = { };
      # HTTP settings live in Home Assistant's state; setting them here raises a repair.
      automation = "!include automations.yaml";
      script = "!include scripts.yaml";
      scene = "!include scenes.yaml";
    };

    extraComponents = [
      "default_config"
      # Not part of default_config; its dependencies are only added when requested here.
      "mcp_server"
      "met"
      "esphome"
      "broadlink"
      "xiaomi_miio"
      "yeelight"
    ];

    # `hass --script check_config` needs colorlog, which upstream only has in checks.
    extraPackages = python3Packages: [ python3Packages.colorlog ];

    customComponents = with pkgs.home-assistant-custom-components; [
      philips_airpurifier_coap
      localtuya
      smartir
    ];
  };

  # Direct LAN access for onboarding and local device control.
  networking.firewall.allowedTCPPorts = [ port ];

  systemd.services.home-assistant = {
    unitConfig.RequiresMountsFor = stateDir;
    serviceConfig = {
      CPUWeight = 200;
    }
    // mkBackgroundLimits {
      memoryHigh = "1536M";
      memoryMax = "2G";
    };
    # Seed only when absent so restarts never replace UI edits.
    preStart = lib.mkAfter ''
      if [ ! -e "${stateDir}/automations.yaml" ] && [ ! -L "${stateDir}/automations.yaml" ]; then
        printf '%s\n' '[]' > "${stateDir}/automations.yaml"
      fi
      if [ ! -e "${stateDir}/scripts.yaml" ] && [ ! -L "${stateDir}/scripts.yaml" ]; then
        printf '%s\n' '{}' > "${stateDir}/scripts.yaml"
      fi
      if [ ! -e "${stateDir}/scenes.yaml" ] && [ ! -L "${stateDir}/scenes.yaml" ]; then
        printf '%s\n' '[]' > "${stateDir}/scenes.yaml"
      fi
    '';
  };
}
