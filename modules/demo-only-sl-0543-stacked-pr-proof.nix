{ inputs, ... }:
{
  perSystem =
    { pkgs, ... }:
    {
      tests.demo-only-sl-0543-stacked-pr-proof =
        pkgs.runCommand "demo-only-sl-0543-stacked-pr-proof"
          {
            marker = inputs.common.lib.ciSnapshotDemoMarker or "missing";
          }
          ''
            if [ "$marker" != sl-0541-stacked-pr-proof-6d3e2bf4 ]; then
              echo "Stacked PR snapshot demo expected the common marker, got: $marker" >&2
              exit 1
            fi
            printf '%s\n' "$marker" | tee "$out"
          '';
    };
}
