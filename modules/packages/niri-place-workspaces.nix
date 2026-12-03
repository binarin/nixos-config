{ ... }:
{
  perSystem =
    { pkgs, ... }:
    {
      packages.niri-place-workspaces = pkgs.writeShellApplication {
        name = "niri-place-workspaces";
        runtimeInputs = with pkgs; [
          jq
          niri
        ];
        text = ''
          # Moves niri's named workspaces to the outputs of the current desk:
          # aux-0 to the laptop panel, aux-9 to the third display, all others
          # to the primary one. Without a laptop or third output, those
          # workspaces go to the primary output too.
          #
          # Outputs are given as connector names (eDP-1) or as
          # "make model serial" descriptions, the ones kanshi matches on.

          usage() {
            echo "usage: niri-place-workspaces --primary OUTPUT [--laptop OUTPUT] [--third OUTPUT]" >&2
            exit 2
          }

          primary=""
          laptop=""
          third=""
          while [[ $# -gt 0 ]]; do
            case "$1" in
              --primary) primary="''${2:?}"; shift 2 ;;
              --laptop) laptop="''${2:?}"; shift 2 ;;
              --third) third="''${2:?}"; shift 2 ;;
              *) usage ;;
            esac
          done
          [[ -n "$primary" ]] || usage

          outputs=$(niri msg -j outputs)

          connector() {
            [[ -n "$1" ]] || return 0
            jq -r --arg o "$1" '
              to_entries[]
              | select(.key == $o
                       or ([.value.make, .value.model, (.value.serial // "Unknown")] | join(" ")) == $o)
              | .key' <<<"$outputs" | head -n1
          }

          primary_c=$(connector "$primary")
          if [[ -z "$primary_c" ]]; then
            echo "niri-place-workspaces: no output $primary" >&2
            exit 1
          fi
          laptop_c=$(connector "$laptop")
          third_c=$(connector "$third")

          workspaces=$(niri msg -j workspaces)
          focused=$(jq -r '.[] | select(.is_focused) | .name // ""' <<<"$workspaces")
          focused_output=$(jq -r '.[] | select(.is_focused) | .output' <<<"$workspaces")

          target() {
            case "$1" in
              aux-0) echo "''${laptop_c:-$primary_c}" ;;
              aux-9) echo "''${third_c:-$primary_c}" ;;
              *) echo "$primary_c" ;;
            esac
          }

          # Named workspaces in the order they are declared in config.kdl,
          # which is the order niri gave them their ids.
          mapfile -t names < <(jq -r 'map(select(.name != null)) | sort_by(.id) | .[].name' <<<"$workspaces")

          for name in "''${names[@]}"; do
            out=$(target "$name")
            current=$(jq -r --arg n "$name" '.[] | select(.name == $n) | .output' <<<"$workspaces")
            if [[ "$current" != "$out" ]]; then
              niri msg action move-workspace-to-monitor --reference "$name" "$out"
            fi
          done

          # Keep the declared order on every output, named workspaces first.
          declare -A next_index
          for name in "''${names[@]}"; do
            out=$(target "$name")
            idx=''${next_index[$out]:-1}
            niri msg action move-workspace-to-index --reference "$name" "$idx"
            next_index[$out]=$((idx + 1))
          done

          if [[ -n "$focused" ]]; then
            niri msg action focus-workspace "$focused"
          elif jq -e --arg o "$focused_output" 'has($o)' <<<"$outputs" >/dev/null; then
            niri msg action focus-monitor "$focused_output"
          fi
        '';
      };
    };
}
