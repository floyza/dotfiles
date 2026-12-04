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

  swapDevices = [
    {
      device = "/var/lib/swapfile";
      size = 16384;
    }
  ];

  services.power-profiles-daemon.enable = true;
  services.logind.settings.Login = {
    HandleLidSwitch = "suspend-then-hibernate";
    HandleLidSwitchExternalPower = "suspend";
    HandleLidSwitchDocked = "ignore";
  };
  systemd.sleep.settings.Sleep.HibernateDelaySec = "1h";

  security.pam.services.swaylock = { };

  my.customData = {
    primaryOutput = {
      id = "eDP-1";
      mode = "1920x1080";
      fps = 60;
    };
    musicDirectory = "/home/gavin/music";
  };

  system.stateVersion = "26.05";
}
