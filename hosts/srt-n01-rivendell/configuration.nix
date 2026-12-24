{
  homelab,
  pkgs,
  ...
}:

{
  imports = [
    ./hardware-configuration.nix
    ./storage.nix
    ../../modules/system/nixos
    ../../services
  ];

  boot = {
    kernelPackages = pkgs.linuxPackages_latest;
    loader = {
      systemd-boot.enable = true;
      efi.canTouchEfiVariables = true;
    };
  };

  # systemd-oomd only watches the background slice (services/shared/resources.nix).
  swapDevices = [
    {
      device = "/var/lib/swapfile";
      size = 8192;
    }
  ];

  # The Wi-Fi dongle presents as a CD-ROM (0bda:1a2b) until switched to NIC mode.
  hardware.usb-modeswitch.enable = true;

  networking = {
    hostName = "srt-n01-rivendell";
    networkmanager.enable = true;
    # Fallbacks so the host can still rebuild while Pi-hole is down.
    nameservers = [
      "127.0.0.1"
      "1.1.1.1"
      "9.9.9.9"
    ];
    firewall = {
      enable = true;
      allowedTCPPorts = [ homelab.firewall.ssh ];
    };
  };

  nixpkgs.config.allowUnfree = true;

  services = {
    xserver = {
      enable = true;
      displayManager.lightdm.enable = true;
      desktopManager.xfce.enable = true;
      xkb = {
        layout = "us";
      };
    };

    pipewire = {
      enable = true;
      alsa = {
        enable = true;
        support32Bit = true;
      };
      pulse.enable = true;
    };

    logind.settings.Login = {
      HandleLidSwitch = "ignore";
      HandleLidSwitchExternalPower = "ignore";
      HandleLidSwitchDocked = "ignore";
      HandleSuspendKey = "ignore";
      HandleHibernateKey = "ignore";
      IdleAction = "ignore";
    };
  };

  systemd.sleep.settings.Sleep = {
    AllowSuspend = "no";
    AllowHibernation = "no";
    AllowHybridSleep = "no";
    AllowSuspendThenHibernate = "no";
  };

  security.rtkit.enable = true;

  programs.firefox.enable = true;

  users.users.nixypanda = {
    isNormalUser = true;
    description = "nixypanda";
    extraGroups = [
      "networkmanager"
      "wheel"
    ];
    openssh.authorizedKeys.keyFiles = [
      ./ssh.pub
    ];
  };

  environment = {
    systemPackages = with pkgs; [
      git
      vim
      wget
    ];
  };

  system.stateVersion = "25.11";
}
