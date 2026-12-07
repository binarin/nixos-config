{ inputs, ... }:
let
  protectedVars = inputs.common.lib.systemdEnvProtected;
in
{
  perSystem =
    { pkgs, ... }:
    {
      packages.ksso = pkgs.callPackage ../../packages/ksso {
        inherit protectedVars;
      };
    };

  flake.overlays.ksso = final: prev: {
    ksso = final.callPackage ../../packages/ksso {
      inherit protectedVars;
    };
  };
}
