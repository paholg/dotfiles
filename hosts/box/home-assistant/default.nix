{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [
    ./automations.nix
    ./dashboards.nix
    ./esphome
    ./snapmaker.nix
  ];

  services.mosquitto = {
    enable = true;
    dataDir = config.custom.drives.data + "/mosquitto";
    listeners = [
      {
        acl = [ "pattern readwrite #" ];
        omitPasswordAuth = true;
        settings.allow_anonymous = true;
        address = "127.0.0.1";
        port = config.custom.ports.mqtt;
      }
    ];
  };

  # Maintain read permissions for group "media"
  users.users.hass = {
    group = lib.mkForce "media";
    homeMode = "2750";
  };
  systemd.services.home-assistant.serviceConfig.UMask = lib.mkForce "0027";

  users.users.zigbee2mqtt.extraGroups = [ "dialout" ];

  # Watchdog: zigbee2mqtt can freeze after an MQTT connack timeout while still
  # appearing active to systemd. Restart it if the HTTP frontend stops responding.
  systemd.services.zigbee2mqtt-watchdog = {
    description = "Zigbee2MQTT watchdog";
    serviceConfig = {
      Type = "oneshot";
      ExecStart = pkgs.writeShellScript "z2m-watchdog" ''
        if ! ${pkgs.curl}/bin/curl -sf \
            --connect-timeout 5 --max-time 10 \
            http://localhost:${toString config.custom.ports.zigbee_frontend}/zigbee/ \
            > /dev/null 2>&1; then
          echo "zigbee2mqtt health check failed, restarting"
          systemctl restart zigbee2mqtt.service
        fi
      '';
    };
  };
  systemd.timers.zigbee2mqtt-watchdog = {
    wantedBy = [ "timers.target" ];
    timerConfig = {
      OnBootSec = "5min";
      OnUnitActiveSec = "5min";
    };
  };

  services.zigbee2mqtt = {
    enable = true;
    dataDir = config.custom.drives.data + "/zigbee2mqtt";
    settings = {
      mqtt = {
        base_topic = "zigbee2mqtt";
        server = "mqtt://127.0.0.1:${toString config.custom.ports.mqtt}";
      };
      serial = {
        adapter = "ember";
        port = "/dev/serial/by-id/usb-Nabu_Casa_ZBT-2_DCB4D90C0A64-if00";
        # See https://www.zigbee2mqtt.io/guide/adapters/emberznet.html
        baudrate = 460800;
        rtscts = true;
      };
      frontend = {
        enabled = true;
        port = config.custom.ports.zigbee_frontend;
        base_url = "/zigbee";
      };
    };
  };

  # Values for `!secret` in the config below.
  age.secrets."home_assistant_secrets.yaml" = {
    file = ../../../secrets/home_assistant_secrets.yaml;
    path = "${config.services.home-assistant.configDir}/secrets.yaml";
    owner = "hass";
  };
  # Home Assistant only reads its secrets as it starts.
  systemd.services.home-assistant.restartTriggers = [
    config.age.secrets."home_assistant_secrets.yaml".file
  ];

  services.home-assistant = {
    enable = true;
    configDir = config.custom.drives.data + "/home-assistant";
    extraComponents = [
      "cast" # Google Cast / Chromecast
      "esphome"
      "local_calendar"
      "met" # Forecast
      "mqtt" # For Zigbee
      "radio_browser"
      # "roborock"
      "timer"
    ];
    customComponents = with pkgs.home-assistant-custom-components; [
      auth_oidc
      uix
    ];
    customLovelaceModules = with pkgs.home-assistant-custom-lovelace-modules; [
      auto-entities
      clock-weather-card
      hourly-weather
      mushroom
    ];

    config = {
      default_config = { };
      auth_oidc = {
        client_id = "home-assistant";
        discovery_url = "https://auth.paholg.com/oauth2/openid/home-assistant/.well-known/openid-configuration";
        display_name = "Login with Kanidm";
        claims = {
          username = "preferred_username";
          display_name = "name";
          groups = "groups";
        };
        roles = {
          admin = "home_assistant_admin@auth.paholg.com";
          user = "home_assistant_user@auth.paholg.com";
        };
        id_token_signing_alg = "ES256";
        features = {
          automatic_person_creation = true;
        };
      };
    };
  };

  services.nginx.virtualHosts."ha.paholg.com" = {
    enableACME = true;
    forceSSL = true;
    locations."/" = {
      proxyPass = "http://127.0.0.1:${toString config.custom.ports.home_assistant}";
      proxyWebsockets = true;
    };
  };
}
