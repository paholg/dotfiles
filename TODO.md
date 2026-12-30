# Temporary workarounds

Things that exist only until something upstream changes. Each entry says where
it lives and what has to happen before it can go. Statuses were last checked on
2026-11-10.

## Waiting on upstream

- **box pinned to the 6.12 LTS kernel** — `hosts/box/nixos.nix`. 6.18 hit a ZFS
  LZ4 decompression oops on this host in May 2026. The default kernel is now
  6.18.62; there is no upstream issue linked, so this needs a deliberate retest
  or a decision to stay on LTS for good.
- **cookit pinned to a commit** — `flake.nix`. "New versions break
  everything"; unpin once cookit is fixed or the config is migrated.
- **steamvr-watchdog** — `hosts/fractal/paho.nix`. Steam's `steamwebhelper`
  aborts with heap corruption when a VR game exits, and afterwards VR Link
  refuses streams from the Steam Frame (`CRemoteClientJobStartStream timed out
  k_ERemoteClientWaitVRConnectionReady` in Steam's `remote_connections.txt`)
  until SteamVR is restarted. The watchdog does that restart. Remove it once
  `coredumpctl list steamwebhelper` stays empty across VR sessions; track
  [SteamVR-for-Linux#964](https://github.com/ValveSoftware/SteamVR-for-Linux/issues/964).
- **roborock** - Re-enable roborock in home-assistant when fixed.
- **spoolman** - Remove the spoolman overlay when able.
- **ESPHome pinned to an older nixpkgs** — `bin/esp`. The flake's fails to
  build: its marshmallow needs flit-core<4, and nixpkgs has 4.2.0. Unpin once
  `nix build --inputs-from . nixpkgs#esphome` works.

## Disabled until fixed

- **playlister** — `hosts/box/nixos.nix`, import commented out until playlister
  uses Tidal's modern API.
