{ self, ... }:
let
  selfLib = self.lib.self;
in
{
  # The default browser: smart-browser-chooser opens the sites it lists in
  # Chrome, everything else in firefox. Imported just before common's firefox:
  # sibling imports' list definitions merge last-first, so home.packages lists
  # it right after firefox's own packages.
  flake.homeModules.smart-browser-chooser =
    { pkgs, ... }:
    {
      key = "nixos-config.modules.home.smart-browser-chooser";

      home.packages = [
        (pkgs.writeShellApplication {
          name = "smart-browser-chooser";
          runtimeInputs = [
            pkgs.shitty-shit-google-chrome
            pkgs.gnugrep
          ];
          text = selfLib.read "bin/smart-browser-chooser";
        })
      ];

      home.file.".local/share/applications/smart-browser-chooser.desktop".source =
        selfLib.file "smart-browser-chooser.desktop";

      xdg.mimeApps.defaultApplications = {
        "x-scheme-handler/http" = "smart-browser-chooser.desktop";
        "x-scheme-handler/https" = "smart-browser-chooser.desktop";
        "x-scheme-handler/file" = "smart-browser-chooser.desktop";
        "text/html" = "smart-browser-chooser.desktop";
      };
    };
}
