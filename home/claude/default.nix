{
  lib,
  pkgs,
  ...
}:
let
  jsonFormat = pkgs.formats.json { };

  markUrgent = msg: {
    hooks = [
      {
        type = "command";
        command = "[ ! -S /run/user/1000/mark-urgent.sock ] || echo $KITTY_PID 'claude: ${msg}' | nc -U /run/user/1000/mark-urgent.sock";
      }
    ];
  };

  # Merged into ~/.claude/settings.json at activation, leaving the rest of the
  # file for Claude Code to manage at runtime. The file gets bind-mounted into
  # devcontainers, so it must be a plain file with no nix store references.
  managedSettings = {
    autoMemoryEnabled = false;
    idleCompaction = false;
    outputStyle = "Concise";

    # The built-in popups arrive late. The hooks below replace them.
    preferredNotifChannel = "notifications_disabled";

    hooks = {
      Stop = [ (markUrgent "finished") ];
      StopFailure = [ (markUrgent "stopped on an error") ];
      # Also covers questions and plan approval.
      PermissionRequest = [ (markUrgent "needs your input") ];
      Elicitation = [ (markUrgent "needs your input") ];
      # permission_prompt, idle_prompt and elicitation_* are left out because they
      # are delayed repeats of the hooks above.
      Notification = [
        (markUrgent "notification" // { matcher = "agent_needs_input|agent_completed"; })
      ];
      # Fires for each todo item. Explicitly empty because the activation merge
      # never deletes keys already in settings.json.
      TaskCompleted = [ ];
    };

    statusLine = {
      type = "command";
      command = "bash ~/.claude/statusline-command.sh";
    };
    enabledPlugins = {
      "cc-plugin-you-should-know@builtin" = true;
    };
  };

  staticSettings = jsonFormat.generate "claude-managed-settings.json" managedSettings;
in
{
  home.activation.claudeSettings =
    lib.hm.dag.entryAfter [ "writeBoundary" ] # bash
      ''
        mkdir -p "$HOME/.claude"
        install -m 555 ${./statusline-command.sh} "$HOME/.claude/statusline-command.sh"
        install -m 444 ${./CLAUDE.md} "$HOME/.claude/CLAUDE.md"

        settings="$HOME/.claude/settings.json"
        if [ ! -e "$settings" ]; then
          echo '{}' > "$settings"
        fi

        merged="$(${lib.getExe pkgs.jq} -n '$dynamic[0] * $static[0]' \
          --slurpfile dynamic "$settings" --slurpfile static ${staticSettings})"
        printf '%s\n' "$merged" > "$settings"
      '';
}
