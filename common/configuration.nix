{
  config,
  pkgs,
  lib,
  ...
}:

let
  wirelessInterface = config.my.customData.wirelessInterface;
in
{
  boot.kernelPackages = pkgs.linuxPackages_latest;
  boot.kernel.sysctl = {
    "kernel.sysrq" = "1";
  };

  time.timeZone = "America/Los_Angeles";

  nixpkgs.config.allowUnfree = true;
  nixpkgs.config.permittedInsecurePackages = [
    "mbedtls-2.28.10"
  ];
  nixpkgs.overlays = [
    (self: super: {
      steam = super.steam.override {
        extraPkgs = pkgs: [
          pkgs.libpng
          pkgs.libsecret
        ];
      };
    })
  ];

  # The global useDHCP flag is deprecated, therefore explicitly set to false here.
  # Per-interface useDHCP will be mandatory in the future, so this generated config
  # replicates the default behaviour.
  # point DNS at dnscrypt-proxy; resolvconf must be off so it doesn't manage this file
  networking.resolvconf.enable = false;
  environment.etc."resolv.conf".text = ''
    nameserver 127.0.0.1
  '';
  programs.steam = {
    enable = true;
    remotePlay.openFirewall = true;
    localNetworkGameTransfers.openFirewall = true;
  };
  networking = {
    networkmanager.enable = true;
    enableIPv6 = false; # vpn might leak if true

    useDHCP = false;
    # automatically opened tcp ports: murmur
    # 41230 is a custom port used for whatever stuff i temporarily need: games, etc
    firewall.allowedTCPPorts = [
      41230
    ];
    # automatically opened udp ports: avahi
    # manually opened: factorio, custom
    firewall.allowedUDPPorts = [
      34197
      41230
    ];
    firewall.enable = true;
    firewall.allowPing = true;

    firewall.extraInputRules = lib.mkIf (wirelessInterface != null && config.networking.nftables.enable) ''
      # NetworkManager's shared Wi-Fi connection serves DHCP and DNS here.
      iifname ${builtins.toJSON wirelessInterface} ip saddr { 0.0.0.0, 10.42.0.0/24 } ip daddr { 255.255.255.255, 10.42.0.1 } udp sport 68 udp dport 67 accept
      iifname ${builtins.toJSON wirelessInterface} ip saddr 10.42.0.0/24 ip daddr 10.42.0.1 meta l4proto { tcp, udp } th dport 53 accept
    '';
    firewall.extraCommands = lib.mkIf (wirelessInterface != null && !config.networking.nftables.enable) (
      let
        interface = lib.escapeShellArg wirelessInterface;
      in
      ''
        iptables -w -A nixos-fw -i ${interface} -s 0.0.0.0,10.42.0.0/24 -d 255.255.255.255,10.42.0.1 -p udp --sport 68 --dport 67 -j nixos-fw-accept
        iptables -w -A nixos-fw -i ${interface} -s 10.42.0.0/24 -d 10.42.0.1 -p udp --dport 53 -j nixos-fw-accept
        iptables -w -A nixos-fw -i ${interface} -s 10.42.0.0/24 -d 10.42.0.1 -p tcp --dport 53 -j nixos-fw-accept
      ''
    );

    nftables.enable = true;

    hosts = {
      "192.168.0.2" = [ "dadbox" ];
      "192.168.0.3" = [ "remotehost" ];
      "192.168.0.4" = [ "donbox" ];
    };
  };

  programs.kdeconnect.enable = true;

  # see https://nixos.wiki/wiki/Encrypted_DNS
  # and https://github.com/DNSCrypt/dnscrypt-proxy/blob/master/dnscrypt-proxy/example-dnscrypt-proxy.toml
  services.dnscrypt-proxy = {
    enable = true;
    settings = {
      ipv6_servers = false;
      require_dnssec = true;

      sources.public-resolvers = {
        urls = [
          "https://raw.githubusercontent.com/DNSCrypt/dnscrypt-resolvers/master/v3/public-resolvers.md"
          "https://download.dnscrypt.info/resolvers-list/v3/public-resolvers.md"
        ];
        cache_file = "/var/lib/dnscrypt-proxy/public-resolvers.md";
        minisign_key = "RWQf6LRCGA9i53mlYecO4IzT51TGPpvWucNSCh1CBM0QTaLn73Y7GFO3";
      };

      server_names = [ "cloudflare" ];
    };
  };

  programs.sway = {
    enable = true;
  };

  programs.ydotool.enable = true;

  # Enable pipewire
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
  };

  security.pam.loginLimits = [
    {
      domain = "gavin";
      item = "nofile";
      type = "hard";
      value = 1048576;
    }
  ];

  virtualisation.docker = {
    enable = true;
    package = pkgs.docker_29;
  };

  users.users.gavin = {
    isNormalUser = true;
    extraGroups = [
      "cdrom"
      "audio"
      "wheel"
      "libvirtd"
      "networkmanager"
      "scanner"
      "lp"
      "docker"
      "wireshark"
      "dialout"
      "ydotool"
    ];
    shell = pkgs.zsh;
  };

  services.locate = {
    enable = true;
    pruneNames = [
      ".snapshots"
      ".bzr"
      ".cache"
      ".git"
      ".hg"
      ".svn"
    ];
  };

  environment.systemPackages = (
    with pkgs;
    [
      wget
      vim
      tmux
      efibootmgr
      unzip
      inetutils
      android-tools
      usbutils # lsusb
      man-pages
      hunspell
      hunspellDicts.en_US

      virt-manager
      dconf # needed for saving settings in virt-manager
      libguestfs # needed for virt-sparsify

      virtiofsd
      config.services.pipewire.package.jack # pw-jack
    ]
  );

  boot.extraModulePackages = [ config.boot.kernelPackages.gcadapter-oc-kmod ];
  # to autoload at boot:
  boot.kernelModules = [ "gcadapter_oc" ];
  services.udev.packages = [
    pkgs.dolphin-emu
  ];

  services.udev.extraRules = ''
    ACTION=="add", ATTR{idVendor}=="26ce", ATTR{idProduct}=="01a2", RUN="${pkgs.bash}/bin/bash -c 'echo 0 >/sys/\$devpath/authorized'"
    ACTION=="add", ATTR{idVendor}=="1b1c", ATTR{idProduct}=="0c1a", RUN="${pkgs.bash}/bin/bash -c 'echo 0 >/sys/\$devpath/authorized'"

    ACTION=="add", ATTR{idVendor}=="2dc8", ATTR{idProduct}=="3106", RUN="${pkgs.kmod}/bin/modprobe xpad", RUN+="${pkgs.bash}/bin/bash -c 'echo 2dc8 3106 > /sys/bus/usb/drivers/xpad/new_id'"

    ATTRS{idVendor}=="057e", ATTRS{idProduct}=="0337", MODE="666", SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device" TAG+="uaccess"
  ''; # last entry is gcc

  environment.pathsToLink = [
    "/share/zsh" # for zsh completion
    "/libexec"
  ]; # for polkit-gnome

  programs.zsh.enable = true;
  programs.zsh.enableCompletion = true;
  programs.zsh.enableGlobalCompInit = false; # home-manager runs compinit; a second run with a different fpath rebuilds .zcompdump every shell
  programs.bash.completion.enable = true;
  users.defaultUserShell = pkgs.zsh;

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  # programs.mtr.enable = true;
  programs.gnupg.agent = {
    enable = true;
    enableSSHSupport = true;
    pinentryPackage = pkgs.pinentry-gnome3;
  };

  # List services that you want to enable:

  security.polkit.enable = true;

  programs.dconf.enable = true;

  hardware.bluetooth.enable = true;
  hardware.bluetooth.powerOnBoot = true;
  services.blueman.enable = true;

  services.gvfs.enable = true;

  nix = {
    # if we have to do this manually partially anyways, it's better to do it 100% manually
    #gc = {
    #  # IMPORTANT! this does NOT garbage collect home-manager roots properly!
    #  # to do so, run nix-collect garbage as your own user
    #  automatic = true;
    #  dates = "weekly";
    #  options = "--delete-older-than 30d";
    #};
    settings = {
      trusted-public-keys = [ "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs=" ];
      substituters = [ "https://nix-community.cachix.org" ];
      auto-optimise-store = true;
    };
    extraOptions = ''
      keep-outputs = true
      keep-derivations = true
      experimental-features = nix-command flakes
    '';
    registry = {
      my = {
        from.type = "indirect";
        from.id = "my";
        to = {
          type = "github";
          owner = "floyza";
          repo = "templates";
        };
      };
    };
  };

  programs.nix-ld.enable = true;

  documentation.dev.enable = true;
  documentation.man.cache.enable = true;
}
