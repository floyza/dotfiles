{
  config,
  lib,
  pkgs,
  ...
}:

{
  my.customData = {
    primaryAudio = "alsa_output.usb-C-Media_Electronics_Inc._USB_Audio_Device-00.analog-stereo";
    secondaryAudio = "alsa_output.pci-0000_08_00.1.hdmi-stereo-extra4";
    primaryOutput = {
      id = "DP-3";
      mode = "3440x1440@160.000hz";
      fps = 160;
    };
    musicDirectory = "/home/gavin/mnt/music";
  };

  services.ollama = {
    enable = true;
    package = pkgs.ollama-rocm;
    port = 11434;
    rocmOverrideGfx = "10.3.0";
  };

  services.printing.enable = true;
  services.printing.drivers = with pkgs; [ brlaser ];

  services.avahi = {
    enable = true;
    openFirewall = true;
    nssmdns4 = true;
    publish = {
      enable = true;
      domain = false;
      userServices = true;
    };
  };

  virtualisation.libvirtd.enable = true;
  virtualisation.docker.enable = true;
  virtualisation.docker.package = pkgs.docker_29; # why is my docker version weird?
  virtualisation.docker.storageDriver = "btrfs"; # NOTE: system specific?
  boot.binfmt.emulatedSystems = [ "aarch64-linux" ];

  hardware.sane.enable = true;
  hardware.sane.extraBackends = [ pkgs.epkowa ];

  hardware.graphics.enable32Bit = true;

  hardware.amdgpu.opencl.enable = true;

  hardware.steam-hardware.enable = true;

  # setup uefi
  boot.loader.systemd-boot.enable = true;
  boot.loader.systemd-boot.editor = false;
  boot.loader.efi.canTouchEfiVariables = true;

  networking.hostName = "dreadnought";
  networking.interfaces.enp4s0.useDHCP = true;
  networking.nftables.enable = lib.mkForce false;

  # remove long delay on startup caused by waiting for availability of ip address
  networking.dhcpcd.extraConfig = ''
    noarp
  '';

  services.fstrim.enable = true;

  services.logind.settings.Login = {
    HandlePowerKey = "ignore";
    HandleRebootKey = "ignore";
  };

  users.users.gavin.openssh.authorizedKeys.keys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAID94ckwO1qnrewCT8QBou/8x+Wj7IUg9x+1/qn25IhVz gavin@Acer-Nitro-5" # acer laptop
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPkz94VB3wSbpCOIvaQ1f9ElZtmkfwQUK2dLdNJ33REa gavin.downard@runbox.com" # hp 655 laptop
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOhZaKnC6FdEL2MBZoPVpXmH0VzIr3QzmASYlFH/EYe0 me@floyza.com"
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPDx/aVrNg3oc/+UEAOi2D2dbBXQCwQCaVtUBspyuD5O gavin.downard@runbox.com" # cruiser
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKVplPXyGYql26uuJqfoHk9UoWEfnHkFQyx/OqBmnwHV me@floyza.com" # mini-schooner
  ];

  services.openssh.enable = true;
  services.openssh.ports = [ 22 ];
  services.openssh.openFirewall = true;
  services.openssh.settings = {
    PasswordAuthentication = false;
    GatewayPorts = "yes";
  };

  services.fail2ban.enable = true; # for ssh

  services.syncthing = {
    enable = true;
    user = "gavin";
    group = "users";
    # config/db live in ~/.config/syncthing; synced folders live wherever they are
    # declared below (i.e. under /home/gavin).
    dataDir = "/home/gavin";
    configDir = "/home/gavin/.config/syncthing";
    openDefaultPorts = true; # tcp/udp 22000, udp 21027
    guiAddress = "127.0.0.1:8384";

    # Nix is now the source of truth: devices/folders added through the web UI
    # will be removed on the next rebuild unless they are declared here.
    overrideDevices = true;
    overrideFolders = true;

    settings = {
      devices = {
        dreadnought = {
          id = "2JSIDV7-7CS3DC4-XZU3PKV-SVVFD3I-OU4RK55-KIHBAWH-N5ATJNY-IWVTCQ6";
        };
        mini-schooner = {
          id = "TCZERUJ-CIVARVW-HXS25EG-54QDGRA-K4NBW6F-KXEFVGN-BKAD7EL-JQKWCAD";
        };
        "personal-phone" = {
          id = "GB7JVFT-NQAIAZK-MNC5ECO-WQAZCHG-6PL55JD-3TNZKQL-WRDOQXB-OYFTCQD";
          name = "Personal Phone";
        };
      };

      folders = {
        "syncthing" = {
          path = "/home/gavin/docs/syncthing";
          label = "docs/syncthing";
          devices = [
            "dreadnought"
            "personal-phone"
          ];
        };
        keepassxc = {
          path = "/home/gavin/docs/keepassxc";
          label = "KeePassXC";
          devices = [ "mini-schooner" ];
        };
      };
    };
  };

  services.snapper.configs = {
    home = {
      SUBVOLUME = "/home/gavin";
      ALLOW_USERS = [ "gavin" ];
      TIMELINE_CREATE = true;
      TIMELINE_CLEANUP = true;
      TIMELINE_LIMIT_HOURLY = "5";
      TIMELINE_LIMIT_DAILY = "7";
      TIMELINE_LIMIT_WEEKLY = "0";
      TIMELINE_LIMIT_MONTHLY = "0";
      TIMELINE_LIMIT_YEARLY = "0";
    };
    personal = {
      SUBVOLUME = "/home/gavin/docs";
      ALLOW_USERS = [ "gavin" ];
      TIMELINE_CREATE = true;
      TIMELINE_CLEANUP = true;
      TIMELINE_LIMIT_HOURLY = "10";
      TIMELINE_LIMIT_DAILY = "10";
      TIMELINE_LIMIT_WEEKLY = "0";
      TIMELINE_LIMIT_MONTHLY = "10";
      TIMELINE_LIMIT_YEARLY = "1";
    };
    games = {
      SUBVOLUME = "/home/gavin/games";
      ALLOW_USERS = [ "gavin" ];
      TIMELINE_CREATE = true;
      TIMELINE_CLEANUP = true;
      TIMELINE_LIMIT_HOURLY = "5";
      TIMELINE_LIMIT_DAILY = "7";
      TIMELINE_LIMIT_WEEKLY = "0";
      TIMELINE_LIMIT_MONTHLY = "0";
      TIMELINE_LIMIT_YEARLY = "0";
    };
  };

  networking = {
    firewall.allowedTCPPorts = [ ];
    firewall.allowedUDPPorts = [ ];
  };

  users.users.samba = {
    isSystemUser = true;
    group = "samba";
  };
  users.groups.samba = { };

  virtualisation.waydroid.enable = true;

  services.samba = {
    enable = true;
    openFirewall = true;
    settings = {
      global = {
        workgroup = "WORKGROUP";
        protocol = "SMB3";
        # Keep the SMB server identity aligned with the host name so UNC paths like \\DREADNOUGHT\family resolve.
        "server string" = "DREADNOUGHT";
        "netbios name" = "DREADNOUGHT";
        "hosts allow" = "192.168.0.0/16 10.42.0.0/24 127.0.0.1";
        "hosts deny" = "0.0.0.0/0";
        "guest account" = "samba";
        "map to guest" = "never";
        "valid users" = "samba";

        "force user" = "samba";

        security = "user";
      };

      # shares
      family = {
        comment = "Public Share";
        path = "/shares/Public";
        browseable = "yes";
        "read only" = "no";
        "guest ok" = "no";
        "create mask" = "0644";
        "directory mask" = "0755";
      };
    };
  };

  services.samba-wsdd = {
    enable = true;
    openFirewall = true;
  };

  system.stateVersion = "21.11";
}
