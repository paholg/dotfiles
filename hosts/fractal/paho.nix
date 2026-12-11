{ lib, pkgs, ... }:
let
  # Restart SteamVR when Steam's web helper has crashed underneath it. The
  # helper dies when a VR game exits, and VR Link then refuses new streams
  # from the Steam Frame until SteamVR is restarted. See TODO.md.
  # https://github.com/ValveSoftware/SteamVR-for-Linux/issues/964
  steamvrWatchdog = pkgs.writeShellApplication {
    name = "steamvr-watchdog";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.gnugrep
      pkgs.networkmanager
      pkgs.procps
      pkgs.systemd
    ];
    text = ''
      uid=$(id -u)
      vr_bin="$HOME/.local/share/Steam/steamapps/common/SteamVR/bin/linux64"
      logs="$HOME/.local/share/Steam/logs"
      steam=/run/current-system/sw/bin/steam

      age() { ps -o etimes= -p "$1" | tr -d ' '; }
      vrserver() { pgrep -U "$uid" -o -f "^$vr_bin/vrserver"; }
      # The browser process of Steam's UI.
      webhelper() { pgrep -U "$uid" -o -f '^\./steamwebhelper -nocrashdialog'; }

      # Whether the headset is connected, going by the last state VR Link logged.
      streaming() {
        local last
        last=$(cat "$logs/driver_vrlink.previous.txt" "$logs/driver_vrlink.txt" 2>/dev/null \
          | grep -aE 'Connection (in)?active at' | tail -n 1) || true
        [[ $last == *"Connection active"* ]]
      }

      # Steam restarts its web helper, sometimes twice, and then itself.
      steam_settled() {
        local wh
        wh=$(webhelper) && [ "$(age "$wh")" -ge 20 ]
      }

      # A web helper younger than vrserver has crashed and come back since SteamVR
      # started, which leaves VR Link unable to connect.
      stale() {
        local vr wh
        vr=$(vrserver) && wh=$(webhelper) || return 1
        steam_settled && [ "$(age "$wh")" -lt "$(age "$vr")" ] && ! streaming
      }

      # vrmonitor outliving vrserver means SteamVR crashed. Steam won't start a
      # new SteamVR while the old vrmonitor is around.
      orphaned() {
        local mon
        ! vrserver >/dev/null \
          && mon=$(pgrep -U "$uid" -o -f "^$vr_bin/vrmonitor") \
          && [ "$(age "$mon")" -ge 60 ]
      }

      # Whether the Steam Frame's wireless adapter has joined the headset's network.
      headset_connected() {
        nmcli -t -f NAME,STATE connection show --active \
          | grep -qxF 'Steam Frame Wireless Adapter:activated'
      }

      # The headset is here but SteamVR is not running at all. Steam doesn't start
      # SteamVR for a stream request, so the request times out.
      missing() { vr_stopped >/dev/null && steam_settled && headset_connected; }

      wait_for() {
        local timeout=$1
        shift
        for _ in $(seq "$timeout"); do
          "$@" >/dev/null && return 0
          sleep 1
        done
        return 1
      }

      vr_stopped() { ! pgrep -U "$uid" -f "^$vr_bin/(vrserver|vrcompositor|vrmonitor)"; }

      # The last line Steam logged about launching SteamVR (-e) or anything else (-v).
      last_launch_line() {
        grep -a 'GameAction \[AppID' "$logs/console_log.txt" 2>/dev/null \
          | grep -a "$1" 'AppID 250820,' | tail -n 1
      }

      # When Steam logged a line, in seconds since the epoch.
      logged_at() { date -d "''${1:1:19}" +%s; }

      # Steam is part way through launching something other than SteamVR. Prompts
      # can wait on the user forever, so only a launch that moved lately counts.
      launching() {
        local last
        last=$(last_launch_line -v) || return 1
        [[ $last != *"changed task to Completed"* && $last != *"changed task to Failed"* && $last != *"failed with"* ]] \
          && [ $(($(date +%s) - $(logged_at "$last"))) -lt 60 ]
      }
      launch_idle() { ! launching; }

      # SteamVR's launch has been waiting, since the given time, on a prompt that
      # Steam's UI never answered. Steam ignores further requests to launch it.
      stuck() {
        local last
        last=$(last_launch_line -e) || return 1
        [[ $last == *"waiting for user response"* ]] && [ "$(logged_at "$last")" -ge "$1" ]
      }

      steam_stopped() { ! pgrep -U "$uid" -x steam; }

      restart_steam() {
        timeout 30 "$steam" -shutdown >/dev/null 2>&1 || true
        if ! wait_for 60 steam_stopped; then
          echo "Steam did not exit; killing it"
          pkill -U "$uid" -KILL -x steam || true
        fi
        # In a unit of its own, so that Steam outlives this service.
        systemd-run --user --quiet --collect "$steam"
      }

      restart() {
        local since restarted_steam=""

        pkill -U "$uid" -TERM -f "^$vr_bin/(vrmonitor|vrserver)" || true
        if ! wait_for 30 vr_stopped; then
          echo "SteamVR did not exit; killing it"
          pkill -U "$uid" -KILL -f "^$vr_bin/" || true
        fi

        since=$(date +%s)
        for attempt in 1 2 3 4 5; do
          # Steam drops a launch request that arrives while it is restarting.
          wait_for 120 steam_settled || true
          # Steam's UI answers the prompts of only one of two launches that
          # overlap, which leaves the other waiting forever.
          wait_for 90 launch_idle || true
          timeout 30 "$steam" steam://rungameid/250820 >/dev/null 2>&1 || true
          if wait_for 60 vrserver; then
            echo "SteamVR is back (attempt $attempt)"
            return 0
          fi
          if [ -z "$restarted_steam" ] && stuck "$since"; then
            echo "SteamVR's launch is stuck in Steam; restarting Steam"
            restart_steam || true
            restarted_steam=1
            since=$(date +%s)
          fi
        done
        echo "Could not start SteamVR" >&2
        return 1
      }

      while true; do
        if stale; then
          echo "Steam's web helper restarted under SteamVR; restarting SteamVR"
          restart || true
        elif orphaned && sleep 10 && orphaned; then
          echo "vrserver is gone but vrmonitor is not; restarting SteamVR"
          restart || true
        elif missing && sleep 10 && missing; then
          echo "Headset is connected but SteamVR is not running; starting SteamVR"
          restart || true
        fi
        sleep 5
      done
    '';
  };
in
{
  imports = [
    ../../home
    ./display_switch.nix
    (import ../../home/gui/niri/mkConfig.nix [
      "base.kdl"
      "paho.kdl"
      "binds.kdl"
      "fractal.kdl"
    ])
  ];
  home.stateVersion = "24.05";

  custom = {
    username = "paho";
    mangohud.enable = true;
    starship.host_color = "cyan";
    swaylock.color = "220044";
    fish_extra_init = # fish
      ''
        set TTY (tty)
        [ "$TTY" = "/dev/tty2" ] && exec "niri-session"
      '';
    devconcurrent = {
      primaryProject = "devconcurrent";
      projects = {
        devconcurrent.path = "~/src/devconcurrent";
        cookit = {
          path = "~/src/cookit";
          devcontainer = {
            remoteEnv.KITTY_PID = "\${localEnv:KITTY_PID}";
            mounts = [
              {
                type = "bind";
                source = "/run/user/1000/mark-urgent.sock";
                target = "/run/user/1000/mark-urgent.sock";
              }
            ];
          };
        };
        models.path = "~/src/models";
        dcex.path = "~/src/dcex";
      };
    };
  };

  programs.obs-studio.enable = true;

  systemd.user.services.steamvr-watchdog = {
    Unit = {
      Description = "Restart SteamVR after Steam's web helper crashes";
      PartOf = [ "graphical-session.target" ];
    };
    Service = {
      ExecStart = lib.getExe steamvrWatchdog;
      Restart = "on-failure";
      RestartSec = 5;
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };

  home.packages = with pkgs; [
    bs-manager
    discover-overlay
    ffmpeg
    obsidian
  ];
}
