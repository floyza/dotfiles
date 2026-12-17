{ ... }:

{
  networking.hostName = "mini-schooner";

  boot.loader.grub = {
    enable = true;
    efiSupport = true;
    useOSProber = true;
    device = "nodev";
  };
  boot.loader.efi = {
    canTouchEfiVariables = true;
    efiSysMountPoint = "/boot/efi";
  };

  services.fstrim.enable = true;

  services.syncthing = {
    enable = true;
    user = "gavin";
    group = "users";
    dataDir = "/home/gavin";
    configDir = "/home/gavin/.config/syncthing";
    openDefaultPorts = true;
    guiAddress = "127.0.0.1:8384";
    overrideDevices = true;
    overrideFolders = true;

    settings = {
      devices.dreadnought.id = "2JSIDV7-7CS3DC4-XZU3PKV-SVVFD3I-OU4RK55-KIHBAWH-N5ATJNY-IWVTCQ6";

      folders.syncthing = {
        path = "/home/gavin/docs/shared";
        label = "Shared";
        devices = [ "dreadnought" ];
      };
    };
  };

  swapDevices = [
    {
      device = "/var/lib/swapfile";
      size = 16384;
    }
  ];

  services.power-profiles-daemon.enable = true;
  services.logind.settings.Login = {
    # Sway shows a confirmation prompt for the power button.
    HandlePowerKey = "ignore";
    HandleLidSwitch = "suspend-then-hibernate";
    HandleLidSwitchExternalPower = "suspend";
    HandleLidSwitchDocked = "ignore";
  };
  systemd.sleep.settings.Sleep.HibernateDelaySec = "1h";

  security.pam.services.swaylock = { };

  my.customData = {
    wirelessInterface = "wlp3s0";
    primaryOutput = {
      id = "eDP-1";
      mode = "1920x1080";
      fps = 60;
    };
    musicDirectory = "/home/gavin/music";
  };

  system.stateVersion = "26.05";
}
