{ lib, pkgs, ... }:
let
  niri-mark-urgent = pkgs.writeShellApplication {
    name = "niri-mark-urgent";
    runtimeInputs = with pkgs; [
      choose
      jq
      libnotify
      niri
    ];
    text = ''
      read -r pid msg

      # Walk up the process tree until we find a PID that owns a niri window.
      windows=$(niri msg -j windows)
      while [ "$pid" -gt 1 ]; do
        id=$(echo "$windows" | jq -r ".[] | select(.pid == $pid) | .id")
        [ -n "$id" ] && break
        pid=$(grep '^PPid:' "/proc/$pid/status" | choose 1) || exit 1
      done

      [ -z "$id" ] && { echo "No niri window found" >&2; exit 1; }
      echo "window $pid"

      # Nothing to flag if the user is already looking at it.
      focused=$(echo "$windows" | jq -r ".[] | select(.is_focused) | .id")
      [ "$id" = "$focused" ] && exit 0

      niri msg action set-window-urgent --id "$id"

      if [ -n "$msg" ]; then
        notify-send -t 5000 "$msg"
      fi
    '';
  };

in
{
  home.packages = [ niri-mark-urgent ];
  systemd.user.sockets.niri-mark-urgent = {
    Unit.Description = "niri-mark-urgent activation socket";
    Socket = {
      ListenStream = "%t/mark-urgent.sock";
      SocketMode = "0666";
      Accept = true;
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };

  systemd.user.services."niri-mark-urgent@" = {
    Unit.Description = "Mark the calling terminal's niri window as urgent";
    Service = {
      ExecStart = lib.getExe niri-mark-urgent;
      StandardInput = "socket";
    };
  };
}
