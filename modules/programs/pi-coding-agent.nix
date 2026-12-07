{
  self,
  ...
}:
{
  flake.homeModules.pi-coding-agent =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      # No output indent and no code-block indent, so text selected in pi's
      # fullscreen view copies without extra leading spaces (SL-245). OSC 8
      # hyperlinks on: pi does not detect foot's support for them.
      piSettings = {
        outputPad = 0;
        markdown.codeBlockIndent = "";
        terminal.hyperlinks = true;
      };

      # pi rewrites settings.json itself (/model, changelog tracking), so a
      # read-only Home Manager symlink would break it: merge the settings into
      # the regular file instead. Untouched when they are already there; on a
      # jq error (invalid JSON, not an object) it warns and leaves the file.
      mergePiSettings = pkgs.writeShellApplication {
        name = "merge-pi-settings";
        runtimeInputs = [
          pkgs.coreutils
          pkgs.jq
        ];
        text = ''
          settings=$1
          overrides=${lib.escapeShellArg (builtins.toJSON piSettings)}

          if [ -e "$settings" ] &&
            jq -e --argjson overrides "$overrides" '. == (. * $overrides)' "$settings" >/dev/null 2>&1; then
            exit 0
          fi

          mkdir -p "$(dirname "$settings")"
          tmp=$(mktemp "$settings.XXXXXX")
          trap 'rm -f "$tmp"' EXIT
          input=/dev/null
          if [ -e "$settings" ]; then
            input=$settings
          fi
          if ! jq --slurp --argjson overrides "$overrides" '
            if length == 0 then $overrides
            elif length == 1 and (.[0] | type) == "object" then .[0] * $overrides
            else error("expected a single JSON object")
            end' "$input" >"$tmp"; then
            echo "merge-pi-settings: left $settings unchanged, it is not a JSON object" >&2
            exit 0
          fi
          if [ -f "$settings" ] && [ ! -L "$settings" ]; then
            chmod --reference="$settings" "$tmp"
          fi
          chmod u+rw "$tmp"
          mv -f "$tmp" "$settings"
        '';
      };
    in
    {
      key = "nixos-config.modules.home.pi-coding-agent";
      imports = [ self.homeModules.agent-skills ];
      home.packages = [ pkgs.pi-with-extensions ];

      home.activation.pi-agent-settings = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
        run ${lib.getExe mergePiSettings} ${lib.escapeShellArg "${config.home.homeDirectory}/.pi/agent/settings.json"}
      '';
    };
}
