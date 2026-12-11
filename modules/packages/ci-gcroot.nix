{ self, ... }:
let
  selfLib = self.lib.self;
in
{
  perSystem =
    { pkgs, ... }:
    let
      src = selfLib.dir' "tools/ci-gcroot";
    in
    {
      # GC roots for CI jobs on the nix builders: on the runners' PATH there
      # (hostPackages in the builders' forgejo-runner settings), and run from
      # this flake by nixos-config's own workflows. It calls the nix on PATH,
      # so the `swl ci env` wrapper applies; no nix is bundled.
      packages.ci-gcroot = pkgs.stdenvNoCC.mkDerivation {
        pname = "ci-gcroot";
        version = "0.1.0";
        inherit src;
        buildInputs = [ pkgs.python3 ];
        dontConfigure = true;
        dontBuild = true;
        installPhase = ''
          runHook preInstall
          install -Dm755 ci_gcroot.py $out/bin/ci-gcroot
          runHook postInstall
        '';
        meta.mainProgram = "ci-gcroot";
      };

      checks.ci-gcroot =
        pkgs.runCommand "ci-gcroot-tests"
          {
            nativeBuildInputs = [ (pkgs.python3.withPackages (ps: [ ps.pytest ])) ];
          }
          ''
            cp ${src}/*.py .
            python3 -m pytest -q -p no:cacheprovider
            touch $out
          '';
    };
}
