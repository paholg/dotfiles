{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.custom.devconcurrent;
  toml = pkgs.formats.toml { };
in
{
  options.custom.devconcurrent = {
    primaryProject = lib.mkOption {
      description = "The project to use when none is given or inferred from the current directory.";
      type = lib.types.nullOr lib.types.str;
      default = null;
    };
    projects = lib.mkOption {
      description = "Projects by name.";
      type = lib.types.attrsOf toml.type;
      default = { };
    };
    worktree = lib.mkOption {
      type = toml.type;
      default = { };
    };
  };

  config = {
    custom.devconcurrent.projects.dotfiles.path = "~/dotfiles";

    xdg.configFile."devconcurrent/config.toml".source = toml.generate "devconcurrent.toml" (
      {
        inherit (cfg) projects worktree;

        hooks = {
          beforeUp = {
            niriWorkspaceTrack = ''
              [ -z "$NIRI_SOCKET" ] && exit
              niri msg --json workspaces | jq -e '.[] | select(.is_focused) | .name != null' >/dev/null && exit
              niri msg action set-workspace-name "$DEVCONCURRENT_WORKSPACE" &&
                fish -c 'ws track "$DEVCONCURRENT_WORKSPACE_PATH"'
            '';
          };

          afterWorktreeCreate = {
            seedDirenv = {
              command = "direnv exec . true || true";
              background = true;
            };

            # Seed a new Rust worktree's target/ with the project's built
            # dependencies. Cargo's freshness check is by mtime, so the copy
            # must not keep anything built from the project's own crates:
            # those are cleaned out, and any directory that can't be cleaned
            # is dropped whole.
            seedCargoTarget = {
              command = ''
                [ -f Cargo.toml ] || exit 0
                src="$DEVCONCURRENT_PROJECT_PATH/target"
                [ -d "$src" ] || exit 0

                local_pkgs=$(cargo metadata --offline --format-version 1 |
                  jq -r '.packages[] | select(.source == null) | "-p", .name')
                [ -n "$local_pkgs" ] || exit 0

                # -a keeps mtimes: without them cargo rebuilds everything.
                cp -a --reflink=auto "$src" target || { rm -rf target; exit 0; }
                for dir in target/*/; do
                  profile=$(basename "$dir")
                  [ "$profile" = debug ] && profile=dev
                  cargo clean --offline --profile "$profile" $local_pkgs || rm -rf "$dir"
                done
              '';
              background = true;
            };
          };

          afterUp = {
            urgent = {
              command = ''
                [ -z "$NIRI_SOCKET" ] || mark-urgent
              '';
              background = true;
            };
          };

          afterDestroy = {
            niriWorkspaceUntrack = ''
              fish -c 'ws untrack "$DEVCONCURRENT_WORKSPACE"'
            '';
          };
        };
      }
      // lib.optionalAttrs (cfg.primaryProject != null) { inherit (cfg) primaryProject; }
    );
  };
}
