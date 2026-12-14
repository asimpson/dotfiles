{
  config,
  lib,
  pkgs,
  ...
}:

let
  shared = import ../shared.nix;
  kolide-key = import ../kolide-key.nix;
  hosts = import ./hosts.nix;
  rofi-clipster = import ../local-packages/rofi-clipster.nix { inherit pkgs; };
  orbitSeed = pkgs.fetchurl {
    name = "orbit-1.65.0";
    url = "https://updates.fleetdm.com/targets/orbit/linux/1.65.0/orbit";
    executable = true;
    hash = "sha256-qBEwQIs7nc/0T6lEaowiiLd1rnZOS9KSJiPt6hZM2h0=";
  };
  orbitSecret = "/etc/nixos/fleet-enroll-secret";
  amp-src = fetchTarball "https://github.com/skissue/amp-flake/archive/main.tar.gz";
  amp-cli = pkgs.callPackage "${amp-src}/cli.nix" { };
  amp-desktop = pkgs.callPackage "${amp-src}/desktop.nix" { inherit amp-cli; };
  flake-compat = import (
    fetchTarball "https://github.com/edolstra/flake-compat/archive/master.tar.gz"
  );
  kolide-flake = flake-compat {
    src = fetchTarball "https://github.com/kolide/nix-agent/archive/main.tar.gz";
  };
  mailmcp = pkgs.buildGoModule {
    pname = "mailmcp";
    version = "0.1.0";
    src = builtins.fetchGit /home/adam/Projects/mailmcp;
    vendorHash = "sha256-VnyIAsIZ9kjbK7LxWvfKpQ1v2KJ2LOGQsDttVHzUHYk=";
    env.CGO_ENABLED = 0;
    doCheck = false;
    ldflags = [ "-s" "-w" ];
  };
in
{
  imports = [
    ./hardware-configuration.nix
    ./backup.nix
    ../scripts.nix
    ../fin/packages.nix
    ../display-config/4k-32in.nix
    kolide-flake.defaultNix.nixosModules.kolide-launcher
  ];

  environment.etc."smtpd/aliases" = {
    text = ''
      root: adam
      patches: adam
    '';
  };

  environment.etc."kolide-k2/secret" = {
    mode = "0600";
    text = kolide-key.kolide-key;
  };

  # Migrate before NixOS removes the old /etc/default/orbit on the first switch.
  system.activationScripts.etc.text = lib.mkBefore ''
    if [ -f /etc/default/orbit ]; then
      if [ ! -e ${orbitSecret} ]; then
        tmp=$(mktemp ${orbitSecret}.XXXXXX) || exit 1
        ${pkgs.gnused}/bin/sed -n 's/^ORBIT_ENROLL_SECRET=\(.\+\)$/\1/p' /etc/default/orbit > "$tmp" &&
          test -s "$tmp" && mv "$tmp" ${orbitSecret} || exit 1
      fi
      if [[ $(readlink /usr/bin/xdg-open) == /nix/store/*-xdg-utils-*/bin/xdg-open ]]; then
        rm /usr/bin/xdg-open
      fi
      if [[ $(readlink /opt/osquery/share/osquery/certs/certs.pem) == /etc/ssl/certs/ca-certificates.crt ]]; then
        rm /opt/osquery/share/osquery/certs/certs.pem
      fi
    fi
  '';

  environment.systemPackages = with pkgs; [
    _1password-gui
    zoom-us
    vscode
    nixfmt
    rofi-clipster
    feh
    pulseaudio
    bat
    lxqt.lxqt-policykit
    impala
    ghostty
    qt6.qtdeclarative
    amp-desktop
    amp-cli
  ];

  system.activationScripts.binbash = {
    text = ''
      if [ ! -f "/bin/bash" ]; then
        ln -sf ${pkgs.bash}/bin/bash /bin/bash
      fi
    '';
  };

  boot = {
    supportedFilesystems = [ "zfs" ];
    zfs.forceImportRoot = false;

    # Bootloader
    loader = {
      systemd-boot.enable = true;
      efi.canTouchEfiVariables = true;
    };

    # v4l2loopback for virtual camera
    extraModulePackages = with config.boot.kernelPackages; [ v4l2loopback ];

    kernelModules = [
      "v4l2loopback"
      "kvm-amd"
      "corefreqk"
      "sg"
    ];

    kernel.sysctl = {
      "net.ipv4.ip_forward" = 1;
      "net.ipv6.conf.all.forwarding" = 1;
    };

    extraModprobeConfig = ''
      install esp4 ${pkgs.coreutils}/bin/false
      install esp6 ${pkgs.coreutils}/bin/false
      install rxrpc ${pkgs.coreutils}/bin/false
    '';

    blacklistedKernelModules = [
      "esp4"
      "esp6"
      "rxrpc"
    ];
  };

  nixpkgs.config.allowUnfree = true;

  nixpkgs.overlays = [
    (self: super: {
      rofi = super.rofi.override {
        plugins = [
          super.rofi-mpd
          super.rofi-emoji
          super.rofi-calc
        ];
      };
      # nixos-26.05's 6.19.12 crashes while selecting IMAP mailboxes with spaces.
      getmail6 =
        if lib.versionAtLeast super.getmail6.version "6.20.01" then
          super.getmail6
        else
          super.getmail6.overrideAttrs (_: {
            version = "6.20.01";
            src = super.fetchFromGitHub {
              owner = "getmail6";
              repo = "getmail6";
              tag = "v6.20.01";
              hash = "sha256-U5/vOpVVuPc1ITn0SCr7bnDFUwSBqFr51dUsyiMbORM=";
            };
          });
    })
  ];

  services.playerctld.enable = true;

  services.opensmtpd = {
    enable = true;
    serverConfiguration = ''
      table aliases file:/etc/smtpd/aliases
      listen on 192.168.122.1 port 25
      action "local_delivery" maildir "~/mail/patches" alias <aliases>
      match from src 192.168.122.0/24 for local action "local_delivery"
      match from any reject
    '';
  };

  systemd = {
    user = {
      services = {
        clipster = {
          enable = true;
          description = "clipster clipboard manager daemon";
          partOf = [ "graphical-session.target" ];
          after = [ "graphical-session-pre.target" ];
          wantedBy = [ "graphical-session.target" ];
          serviceConfig = {
            ExecStart = "${pkgs.clipster}/bin/clipster -d";
            Restart = "always";
          };
        };
        sunshine.environment = {
          XDG_DATA_DIRS = lib.mkForce "${pkgs.sunshine}/share:${pkgs.hicolor-icon-theme}/share";
          GDK_PIXBUF_MODULE_FILE = "${pkgs.librsvg}/lib/gdk-pixbuf-2.0/2.10.0/loaders.cache";
        };
      };
    };
    services = {
      mailmcp = {
        description = "Read-only notmuch MCP server for the llm sandbox";
        wantedBy = [ "multi-user.target" ];
        wants = [ "libvirtd.service" ];
        after = [ "libvirtd.service" ];
        serviceConfig = {
          User = "adam";
          ExecStart = "${mailmcp}/bin/mailmcp -notmuch ${pkgs.notmuch}/bin/notmuch serve -http 192.168.122.1:8765";
          EnvironmentFile = "/home/adam/mailmcp.token";
          Restart = "on-failure";
          RestartSec = "2s";
          ProtectSystem = "strict";
          ProtectHome = "read-only";
          PrivateTmp = true;
          NoNewPrivileges = true;
        };
      };
      opensmtpd = {
        wants = [ "libvirtd.service" ];
        after = [ "libvirtd.service" ];
        serviceConfig = {
          Restart = "on-failure";
          RestartSec = "2s";
        };
      };
      orbit = {
        description = "Fleet Orbit osquery";
        wants = [ "network-online.target" ];
        after = [ "network-online.target" ];
        wantedBy = [ "multi-user.target" ];
        path = [ pkgs.xdg-utils ];
        environment = {
          ORBIT_ROOT_DIR = "/var/lib/orbit";
          ORBIT_FLEET_URL = "https://grafanalabs.cloud.fleetdm.com";
          ORBIT_FLEET_CERTIFICATE = "/etc/ssl/certs/ca-certificates.crt";
          ORBIT_ENROLL_SECRET_PATH = "%d/enroll-secret";
          ORBIT_FLEET_DESKTOP = "true";
          ORBIT_ENABLE_SCRIPTS = "true";
          ORBIT_DISABLE_SETUP_EXPERIENCE = "true";
        };
        # Fleet owns the live binaries. Never roll them back on a NixOS rebuild.
        preStart = ''
          cd "$STATE_DIRECTORY"
          if [ ! -x bin/orbit/linux/stable/orbit ]; then
            install -Dm755 ${orbitSeed} bin/orbit/linux/stable/orbit
          fi
          if [ ! -x bin/orbit/orbit ]; then
            ln -sfn linux/stable/orbit bin/orbit/orbit
          fi
        '';
        serviceConfig = {
          TimeoutStartSec = 0;
          LoadCredential = "enroll-secret:${orbitSecret}";
          ExecStart = "/var/lib/orbit/bin/orbit/orbit";
          Restart = "always";
          RestartSec = 1;
          CPUQuota = "20%";
          StateDirectory = "orbit";
        };
      };
      backupmail = {
        path = [ pkgs.age ];
        script = ''
          set -eu
          ${pkgs.getmail6}/bin/getmail
          ${pkgs.notmuch}/bin/notmuch new
        '';
        serviceConfig = {
          User = "adam";
        };
        startAt = "hourly";
      };
      notmuch-patches = {
        description = "Index agent patches into notmuch";
        conflicts = [ "backupmail.service" ];
        script = ''
          ${pkgs.notmuch}/bin/notmuch new
          ${pkgs.notmuch}/bin/notmuch tag +patch -new -- folder:patches and not tag:patch
        '';
        serviceConfig = {
          User = "adam";
          Type = "oneshot";
        };
      };
    };
    timers = {
      notmuch-patches = {
        wantedBy = [ "timers.target" ];
        timerConfig = {
          OnUnitActiveSec = "5m";
          OnBootSec = "1m";
        };
      };
    };
  };

  time.timeZone = "America/New_York";

  nix = {
    settings = {
      auto-optimise-store = true;
      allowed-users = [ "@wheel" ];
      trusted-substituters = [ "file:///var/nix-cache" ];
    };
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 30d";
    };
  };
  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    pulse.enable = true;
  };
  security.polkit.enable = true;
  programs.nix-ld = {
    enable = true;
    libraries = with pkgs; [
      glibc
      stdenv.cc.cc.lib
      zlib
      openssl
      curl
      xz
      bzip2
      systemd
    ];
  };
  programs.dconf.enable = true;
  programs.zsh.enable = true;
  programs.ssh.startAgent = true;
  programs._1password-gui = {
    enable = true;
    polkitPolicyOwners = [ "adam" ];
  };

  security.pam = {
    u2f.enable = true;
    u2f.settings.cue = true;
    u2f.settings.authFile = "/home/adam/.config/Yubico/u2f_keys";

    services = {
      login.u2fAuth = true;
      login.fprintAuth = false;
      lightdm.u2fAuth = true;
      sudo.u2fAuth = true;
      sudo.fprintAuth = false;
      lightdm.enableGnomeKeyring = true;
      login.enableGnomeKeyring = true;
    };
  };

  security.pki.certificates = [ shared.local_cert ];

  networking = {
    useNetworkd = true;
    useDHCP = false;
    extraHosts = hosts.hosts;
    firewall = {
      enable = true;
      allowedTCPPorts = [
        3000
        8080
      ];
      allowedUDPPorts = [ 41641 ];
      checkReversePath = "loose";
      extraCommands = hosts.extra + ''
        iptables -A nixos-fw -p tcp -s 192.168.122.0/24 --dport 25 -j nixos-fw-accept
        iptables -A nixos-fw -p tcp -s 192.168.122.0/24 --dport 8765 -j nixos-fw-accept
      '';
    };
    hostName = "fin2";
    hostId = "5a488f19";
    iproute2.enable = true;
    wireless = {
      iwd = {
        enable = true;
      };
    };
  };

  systemd.network = {
    enable = true;

    links."10-wan" = {
      matchConfig.MACAddress = "9c:6b:00:9a:f7:29";
      linkConfig = {
        Name = "wan";
        WakeOnLan = "magic";
      };
    };

    networks."20-wan" = {
      matchConfig.Name = "wan";
      networkConfig = {
        DHCP = "yes";
      };
      dhcpV4Config = {
        RouteMetric = 100;
      };
    };
  };

  fonts = {
    enableDefaultPackages = true;
    # Give fonts to 32-bit binaries too (e.g. steam).
    fontconfig.cache32Bit = true;
    packages = with pkgs; [
      hack-font
      google-fonts
      liberation_ttf
      open-sans
      roboto
      roboto-mono
    ];
  };
  hardware.logitech.wireless.enable = true;
  hardware.i2c.enable = true; # needed for ddc

  # Docker configuration
  virtualisation = {
    spiceUSBRedirection.enable = true;
    libvirtd = {
      enable = true;

      qemu = {
        package = pkgs.qemu_kvm;
        runAsRoot = true;
        swtpm.enable = true;
        vhostUserPackages = [ pkgs.virtiofsd ];
      };
    };
    docker = {
      enable = true;
      autoPrune.enable = true;
    };
  };

  services = {
    kolide-launcher.enable = true;
    sunshine = {
      enable = true;
      capSysAdmin = true;
    };
    picom = {
      enable = true;
      vSync = true;
      backend = "glx";
      settings.unredir-if-possible = true;
    };
    timesyncd = {
      enable = true;
      servers = [ "time.google.com" ];
    };
    fwupd.enable = true;
    cron.enable = true;
    udev = {
      extraRules = ''
        LABEL="gmk pro regular user access"
        SUBSYSTEMS=="usb", ATTRS{idVendor}=="320f", ATTRS{idProduct}=="5044", TAG+="uaccess"
      '';
    };
    xserver = {
      xkb = {
        layout = "us";
      };
      enable = true;
      desktopManager = {
        xterm.enable = false;
      };

      windowManager.i3 = {
        enable = true;
        extraPackages = with pkgs; [
          i3status # gives you the default i3 status bar
        ];
      };
    };
    displayManager = {
      defaultSession = "none+i3";
    };
    openssh = {
      enable = true;
      ports = [ 2222 ];
    };
    tailscale.enable = true;
    resolved.enable = true;
    gnome.sushi.enable = true;
    gnome.gcr-ssh-agent.enable = false; # https://search.nixos.org/options?channel=25.11&show=services.gnome.gcr-ssh-agent.enable&query=services.gnome.gcr-ssh-agent.enable
    printing = {
      enable = true;
      drivers = [ pkgs.brlaser ];
    };
    avahi = {
      enable = true;
      nssmdns4 = true;
    };
    gnome.gnome-keyring.enable = true;
  };

  users.users.adam = {
    isNormalUser = true;
    shell = pkgs.zsh;
    extraGroups = [
      "audio"
      "video"
      "libvirtd"
      "lp"
      "wheel"
      "docker"
      "i2c"
    ];
  };

  system.autoUpgrade.enable = true;

  hardware.cpu.amd.updateMicrocode = config.hardware.enableRedistributableFirmware;

  hardware.enableRedistributableFirmware = true;

  system.stateVersion = "24.05";
}
