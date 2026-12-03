{
  config,
  osConfig,
  lib,
  pkgs,
  ...
}:

let
  cfg = osConfig.my.customData;
in
{
  home.packages = with pkgs; [
    wl-clipboard
    ## used by ~/bin/screenshot.sh
    grim
    slurp
  ];

  programs.waybar = {
    enable = true;
    style = builtins.readFile ./waybar-style.css;
    # style = ''
    #   window#waybar {
    #     background-color: rgba(40, 40, 40, .8);
    #   }
    # '';
    settings = [
      {
        position = "top";
        modules-left = [
          "sway/workspaces"
          "sway/mode"
          "wlr/taskbar"
        ];
        modules-center = [ "sway/window" ];
        modules-right =
          [
            "tray"
            "cpu"
            "memory"
          ]
          ++ lib.optional (osConfig.networking.hostName == "mini-schooner") "battery"
          ++ [
            "clock"
            "pulseaudio"
            "mpd"
          ];
        "tray" = {
          icon-size = 18;
          spacing = 8;
        };
        battery = {
          format = "Battery {capacity}%";
          format-charging = "Charging {capacity}%";
          states.critical = 10;
        };
        clock = {
          format = "{:%A, %B %d, %Y - %R}";
          tooltip-format = "<tt>{calendar}</tt>";
          calendar = {
            format = {
              months = "<span color='#ffead3'><b>{}</b></span>";
              days = "<span color='#ecc6d9'><b>{}</b></span>";
              weeks = "<span color='#99ffdd'><b>W{}</b></span>";
              weekdays = "<span color='#ffcc66'><b>{}</b></span>";
              today = "<span color='#ff6699'><b><u>{}</u></b></span>";
            };
          };
        };
        "wlr/taskbar" = {
          on-click = "activate";
          on-click-right = "close";
        };
      }
    ];
  };

  # KeePassXC needs to be running for the browser extension to work, but it must
  # never show a window. Started with the graphical session, hidden to the tray.
  systemd.user.services.keepassxc = {
    Unit = {
      Description = "KeePassXC (background)";
      PartOf = [ "graphical-session.target" ];
      After = [ "graphical-session.target" ];
      Requisite = [ "graphical-session.target" ];
    };
    Service = {
      # sway spawns waybar, not systemd, so give the bar a moment to register the
      # StatusNotifierWatcher before KeePassXC looks for a tray to hide into.
      ExecStartPre = "${pkgs.coreutils}/bin/sleep 3";
      ExecStart = "${pkgs.keepassxc}/bin/keepassxc --minimized";
      Restart = "on-failure";
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };

  wayland.windowManager.sway = {
    enable = true;
    wrapperFeatures.gtk = true;
    config =
      let
        modifier = config.wayland.windowManager.sway.config.modifier;
      in
      {
        bars = [
          {
            command = "${pkgs.waybar}/bin/waybar";
            fonts = { };
          }
        ];
        defaultWorkspace = "workspace number 1";
        window.titlebar = false;
        floating.titlebar = false;
        keybindings =
          let
            pactl = "${pkgs.pulseaudio}/bin/pactl";
            wofi = "${pkgs.wofi}/bin/wofi";
            jq = "${pkgs.jq}/bin/jq";
          in
          lib.mkOptionDefault {
            "XF86AudioRaiseVolume" = "exec ${pactl} set-sink-volume 0 +5%";
            "XF86AudioLowerVolume" = "exec ${pactl} set-sink-volume 0 -5%";
            "XF86AudioMute" = "exec ${pactl} set-sink-mute 0 toggle";
            "XF86AudioPlay" = "exec playerctl play";
            "XF86AudioPause" = "exec playerctl pause";
            "XF86AudioPrev" = "exec playerctl previous";
            "XF86AudioNext" = "exec playerctl next";
            "${modifier}+Shift+a" = "exec ${pactl} set-default-sink ${cfg.primaryAudio}";
            "${modifier}+Shift+s" = "exec ${pactl} set-default-sink ${cfg.secondaryAudio}";
            "${modifier}+Shift+r" = ''
              exec 'for id in $(pw-dump | ${jq} '"'"'.[] | select(.props."metadata.name" == "default") | .metadata | .[] | select (.key == "target.object") | .subject'"'"'); do pw-metadata -- $id target.node -1 ; pw-metadata -- $id target.object -1 ; done'
            '';
            "${modifier}+d" = "exec ${wofi} --show=drun";
            "${modifier}+Shift+d" = "exec ${wofi} --show=run";
            "${modifier}+Tab" = "workspace back_and_forth";
            "${modifier}+e" = "exec emacs";
            "${modifier}+p" = "exec mpc toggle";
            "${modifier}+t" = ''exec sleep 1 && ydotool type "$(wl-paste)"'';
            "${modifier}+i" = "exec ~/bin/screenshot.sh";
            "${modifier}+Shift+i" = "exec ~/bin/screenshot.sh --query-rect";
            "${modifier}+m" = "mode passthrough";
          };
        modes = {
          passthrough = {
            "${modifier}+m" = "mode default";
          };
        };
        input."*" = {
          accel_profile = "flat";
          pointer_accel = "-0.3";
          xkb_layout = "us";
          xkb_options = "compose:ralt";
        };
        output =
          let
            background = ./wallpaper.png;
          in
          {
            "*" = {
              bg = "${background} fill";
              adaptive_sync = "on";
            };
            "${cfg.primaryOutput.id}" = {
              mode = "${cfg.primaryOutput.mode}";
              # pos = "0 0";
              subpixel = "rgb";
            };
          };
        # workspaceOutputAssign = map (name: {
        #   output = output-primary;
        #   workspace = name;
        # }) [ "1" "2" "3" "4" "5" ];
        startup = [
          { command = "${pkgs.mako}/bin/mako"; }
          { command = "${pkgs.polkit_gnome}/libexec/polkit-gnome-authentication-agent-1"; }
          { command = "fcitx5 -d"; }
          # { command = "show-me.sh"; }
        ];
        terminal = "foot";
        modifier = "Mod4"; # super

        gaps.inner = 5;
      };
  };
}
