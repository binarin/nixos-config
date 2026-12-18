{ lib, ... }:
let
  filesDir = ../ansible/playbooks/pve/files;
  # The tests need the Python modules and the shell hook wrappers beside them.
  src = lib.fileset.toSource {
    root = filesDir;
    fileset = lib.fileset.fileFilter (file: file.hasExt "py" || file.hasExt "sh") filesDir;
  };
in
{
  perSystem =
    { pkgs, ... }:
    {
      tests.pve-scripts =
        pkgs.runCommand "pve-scripts-tests"
          {
            nativeBuildInputs = [
              pkgs.python3
              pkgs.util-linux
            ];
          }
          ''
            cp -r ${src}/. .
            chmod -R u+w .
            python3 -I -m unittest discover -p 'test_*.py' -v
            touch $out
          '';
    };
}
