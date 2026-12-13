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
        doCheck = true;
        checkPhase = ''
          runHook preCheck
          ${pkgs.python3.withPackages (ps: [ ps.pytest ])}/bin/python3 -m pytest -q -p no:cacheprovider
          runHook postCheck
        '';
        installPhase = ''
          runHook preInstall
          install -Dm755 ci_gcroot.py $out/bin/ci-gcroot
          runHook postInstall
        '';
        meta.mainProgram = "ci-gcroot";
      };
    };
}
