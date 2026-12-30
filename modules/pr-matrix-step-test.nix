_: {
  perSystem =
    { pkgs, ... }:
    {
      tests.pr-matrix-step =
        pkgs.runCommand "pr-matrix-step-test"
          {
            nativeBuildInputs = [
              pkgs.jq
              (pkgs.python3.withPackages (ps: [ ps.pyyaml ]))
            ];
          }
          ''
            python3 ${../scripts/check-pr-matrix-step.py} ${../.forgejo/workflows/fork-pr.yaml}
            touch $out
          '';
    };
}
