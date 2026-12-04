{ pkgs, ... }:

{
  home.stateVersion = "26.05";

  wayland.windowManager.sway.config.input."type:touchpad" = {
    natural_scroll = "enabled";
    tap = "enabled";
  };

  services.swayidle = {
    enable = true;
    events.before-sleep = "${pkgs.swaylock}/bin/swaylock -fF -c 1D2021";
    timeouts = [
      {
        timeout = 600;
        command = ''${pkgs.sway}/bin/swaymsg "output * power off"'';
        resumeCommand = ''${pkgs.sway}/bin/swaymsg "output * power on"'';
      }
    ];
  };
}
