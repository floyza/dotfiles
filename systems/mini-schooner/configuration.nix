{ ... }:

{
  networking.hostName = "mini-schooner";

  boot.loader.grub = {
    enable = true;
    efiSupport = true;
    device = "nodev";
  };
  boot.loader.efi = {
    canTouchEfiVariables = true;
    efiSysMountPoint = "/boot/efi";
  };

  services.fstrim.enable = true;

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
