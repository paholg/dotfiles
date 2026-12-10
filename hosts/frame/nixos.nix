{
  lib,
  pkgs,
  ...
}:
{
  imports = [
    ./hardware-configuration.nix
  ];

  age.secrets."frame_shell_init.sh" = {
    file = ../../secrets/frame_shell_init.sh;
    owner = "paho";
  };

  system.stateVersion = "23.11";
  networking.hostName = "frame";

  boot.initrd.luks.devices."luks-0f2fe45b-6e0e-4cb6-b9ee-87b639fb04cb".device =
    "/dev/disk/by-uuid/0f2fe45b-6e0e-4cb6-b9ee-87b639fb04cb";

  networking.networkmanager.enable = true;
  networking.networkmanager.wifi.powersave = false;

  boot.extraModprobeConfig = ''
    options btusb enable_autosuspend=n
  '';

  services.pipewire.wireplumber.extraConfig."10-bluez" = {
    "monitor.bluez.properties" = {
      "bluez5.enable-sbc-xq" = true;
      "bluez5.enable-msbc" = true;
      "bluez5.enable-hw-volume" = true;
      "bluez5.hfphsp-backend" = "native";
    };
  };

  # Name the built-in audio cards for what they drive.
  services.pipewire.wireplumber.extraConfig."51-rename-builtin-cards" = {
    "monitor.alsa.rules" = [
      {
        # Ryzen HD Audio Controller: internal speakers, jack, and mic.
        matches = [ { "device.name" = "alsa_card.pci-0000_c1_00.6"; } ];
        actions.update-props = {
          "device.description" = "Laptop";
          "device.nick" = "Laptop";
        };
      }
      {
        # Radeon High Definition Audio Controller: HDMI/DisplayPort audio.
        matches = [ { "device.name" = "alsa_card.pci-0000_c1_00.1"; } ];
        actions.update-props = {
          "device.description" = "Monitor";
          "device.nick" = "Monitor";
        };
      }
    ];
  };

  services.logind.settings.Login = {
    HandlePowerKey = "suspend";
    HandleLidSwitchExternalPower = "ignore";
  };

  services.tailscale.enable = true;

  # Remote builds (`just swb`) are started by the nix daemon, as root. Give it
  # ssh agent access.
  systemd.services.nix-daemon.environment = {
    SSH_AUTH_SOCK = "/run/user/1000/ssh-agent";
    NIX_SSHOPTS = "-F /home/paho/.ssh/config";
  };
  programs.ssh.knownHosts =
    let
      keys = import ../../keys.nix;
      hosts = import ../../router/hosts.nix;
    in
    {
      box = {
        hostNames = [
          "home.paholg.com"
          hosts.box.address
        ];
        publicKey = keys.box.system;
      };
      fractal = {
        hostNames = [ hosts.fractal.address ];
        publicKey = keys.fractal.system;
      };
    };

  # Need to install here for polit rules to be picked up.
  environment.systemPackages = with pkgs; [
    quickemu
  ];
  services.samba.enable = true;

  # Override the shared-module default; frame uses docker instead.
  virtualisation.podman = {
    enable = false;
    dockerCompat = false;
  };

  security.pki.certificateFiles = [ ./devconcurrentCA.pem ];

  virtualisation.docker.enable = true;
  users.users.paho.extraGroups = [ "docker" ];

  # Cap aggregate container memory so a runaway pile of devcontainers gets
  # OOM-killed within the slice instead of thrashing swap and hanging the host.
  virtualisation.docker.daemon.settings."cgroup-parent" = "docker.slice";
  systemd.slices.docker.sliceConfig = {
    MemoryMax = "20G"; # hard cap, scoped OOM-kill
    MemorySwapMax = "4G"; # bound swap to avoid thrash
  };

  # Keep exec sessions live when switching.
  systemd.services.docker.restartIfChanged = false;

  services.power-profiles-daemon.enable = true;

  # Allow any USB device to wake from suspend.
  services.udev.extraRules = ''
    ACTION=="add", SUBSYSTEM=="usb", DRIVERS=="usb", ATTR{power/wakeup}="enabled"
  '';

  # ****************************************************************************
  # Fingerprint
  services.fprintd = {
    enable = true;
  };

  # Start the driver at boot
  systemd.services.fprintd = {
    wantedBy = [ "multi-user.target" ];
    serviceConfig.type = "simple";
  };

  # ****************************************************************************
  # Vanta
  systemd.services.vanta_manager = {
    description = "Start vanta container";
    wantedBy = [ "multi-user.target" ];
    after = [
      "network-online.target"
      "docker.service"
    ];
    wants = [ "network-online.target" ];
    requires = [ "docker.service" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStart = "${lib.getExe pkgs.docker} start vanta";
      ExecStop = "${lib.getExe pkgs.docker} stop vanta";
    };
  };

  # Disable Panel Self Refresh to work around DMCUB / flip_done freezes on
  # Phoenix DCN 3.1.4. Trades some idle power for stability.
  # https://community.frame.work/t/dcmub-error-on-bios-3-05-kernel-6-13-1-hit-a-very-nasty-amdgpu-bug-on-framework-laptop-13-amd-ryzen-7-7840u/65371
  boot.kernelParams = [ "amdgpu.dcdebugmask=0x10" ];

  # ****************************************************************************
  # v4l2loopback for OBS virtual camera
  programs.obs-studio = {
    enable = true;
    enableVirtualCamera = true;
  };
}
