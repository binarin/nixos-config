{ self, ... }:
let
  selfLib = self.lib.self;
in
{
  perSystem =
    { pkgs, lib, ... }:
    let
      script = pkgs.writers.writePython3Bin "niri-place-workspaces" {
        libraries = [ pkgs.python3Packages.kdl-py ];
        flakeIgnore = [ "E501" ];
      } (selfLib.read' "packages/niri-place-workspaces/niri_place_workspaces.py");
    in
    {
      packages.niri-place-workspaces = pkgs.symlinkJoin {
        name = "niri-place-workspaces";
        paths = [ script ];
        nativeBuildInputs = [ pkgs.makeWrapper ];
        postBuild = ''
          wrapProgram $out/bin/niri-place-workspaces --prefix PATH : ${lib.makeBinPath [
              pkgs.niri
              pkgs.kanshi
            ]}
        '';
        meta.mainProgram = "niri-place-workspaces";
      };
    };
}
