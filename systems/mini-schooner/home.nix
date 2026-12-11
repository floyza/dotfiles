{ lib, pkgs, ... }:

{
  home.stateVersion = "26.05";

  programs.keepassxc.settings.Security.QuickUnlock = false;

  wayland.windowManager.sway.config.input."type:touchpad" = {
    natural_scroll = "enabled";
    tap = "enabled";
  };

  wayland.windowManager.sway.config.keybindings = lib.mkOptionDefault {
    "--no-repeat XF86PowerOff" = ''
      exec ${pkgs.sway}/bin/swaynag -t warning -m 'Shut down mini-schooner?' -s Cancel -Z 'Shut down' '${pkgs.systemd}/bin/systemctl poweroff'
    '';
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
