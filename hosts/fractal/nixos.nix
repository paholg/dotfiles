{ pkgs, ... }:
{
  imports = [
    ./hardware-configuration.nix
    ./guest-tv.nix
  ];
  system.stateVersion = "23.11";
  networking.hostName = "fractal";

  swapDevices = [
    {
      device = "/var/lib/swapfile";
      size = 65 * 1024;
    }
  ];

  # Need to install here for polit rules to be picked up.
  environment.systemPackages = [ pkgs.quickemu ];
  virtualisation.spiceUSBRedirection.enable = true;

  # Log every authorization decision, to diagnose intermittent VT switch
  # failures.
  security.polkit.extraArgs = [ "--log-level=debug" ];

  # HP EX920 (SM2262, fw SVN163) has a broken NVMe FLUSH: ~240ms/fsync.
  # Its volatile write cache is already disabled (WCE=0), so writes are
  # durable on completion and FLUSH is unnecessary — tell the kernel to stop
  # issuing it. ~2000x faster fsync, no durability loss, no throughput cost.
  services.udev.extraRules = ''
    ACTION=="add|change", SUBSYSTEM=="block", ATTRS{model}=="HP SSD EX920 1TB*", ATTR{queue/write_cache}="write through"
  '';

  # For display-switch
  hardware.i2c.enable = true;

  # Steam drives the Steam Frame wireless adapter through NetworkManager.
  networking.networkmanager.enable = true;
  # The adapter joins the headset's hidden 6 GHz network. Under the default
  # world regulatory domain, 6 GHz is disabled and most of 5 GHz is
  # passive-scan only, so the network is never found.
  boot.extraModprobeConfig = ''
    options cfg80211 ieee80211_regdom=US
  '';

  # Name the USB audio outputs for what is plugged into them.
  services.pipewire.wireplumber.extraConfig."51-rename-outputs" = {
    "monitor.alsa.rules" = [
      {
        # USB to 3.5mm dongle.
        matches = [ { "node.name" = "~alsa_output.usb-KTMicro_KT_USB_Audio-00.*"; } ];
        actions.update-props = {
          "node.description" = "Headphones";
          "node.nick" = "Headphones";
        };
      }
      {
        # DAC/amp.
        matches = [ { "node.name" = "~alsa_output.usb-SUCA_AUDIO_USB_HIFI_AUDIO_5000000001-01.*"; } ];
        actions.update-props = {
          "node.description" = "Speakers";
          "node.nick" = "Speakers";
        };
      }
    ];
  };

  # A sink that plays on both the TV and the Steam Frame.
  # https://docs.pipewire.org/page_module_combine_stream.html
  services.pipewire.extraConfig.pipewire."50-tv-frame" = {
    "context.modules" = [
      {
        name = "libpipewire-module-combine-stream";
        args = {
          "combine.mode" = "sink";
          "node.name" = "tv_frame";
          "node.description" = "TV / Frame";
          "combine.props"."audio.position" = [
            "FL"
            "FR"
          ];
          "stream.rules" = [
            {
              matches = [
                { "node.name" = "vrlink-sink"; }
                { "node.name" = "alsa_output.pci-0000_03_00.1.hdmi-stereo-extra3"; }
              ];
              actions.create-stream = { };
            }
          ];
        };
      }
    ];
  };

  # Containers
  virtualisation.podman = {
    enable = false;
    dockerCompat = false;
  };
  virtualisation.docker.enable = true;
  users.users.paho.extraGroups = [
    "docker"
  ];

  # Keep exec sessions live when switching.
  systemd.services.docker.restartIfChanged = false;

  # For rebinding mouse
  services.ratbagd.enable = true;

  # Might be causing amdgpu page faults?
  # services.lact.enable = true;
  # hardware.amdgpu.overdrive.enable = true;

  programs.gamemode.enable = true;

  programs.steam = {
    enable = true;
    package = pkgs.steam.override {
      # Hack to fix Proton games using the wrong timezone.
      # https://github.com/NixOS/nixpkgs/issues/338266#issuecomment-2419568331
      extraBwrapArgs = [ "--unsetenv TZ" ];
    };
    remotePlay.openFirewall = true;
    dedicatedServer.openFirewall = true;
    localNetworkGameTransfers.openFirewall = true;

    protontricks.enable = true;
  };
}
