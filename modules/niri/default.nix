{ self, ... }:
let
  selfLib = self.lib.self;
in
{
  # This repo's part of common's niri home module: the outputs' settings
  # (dynamic-outputs.kdl, which names the machines' monitors), sshmenu for
  # Mod+Semicolon and the niri-desk projects. Imported just before common's
  # niri: sibling imports' list definitions merge last-first, so home.packages
  # lists sshmenu where niri's own packages go.
  flake.homeModules.niri-local =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      key = "nixos-config.modules.home.niri-local";

      home.packages = [
        self.packages."${pkgs.stdenv.hostPlatform.system}".sshmenu
      ];

      home.localCheckoutLinks.files."${lib.removePrefix "${config.home.homeDirectory}/" config.xdg.configHome}/niri/dynamic-outputs.kdl" =
        {
          checkout = "nixos-config";
          source = "modules/niri/dynamic-outputs.kdl";
          fallback = selfLib.file' "modules/niri/dynamic-outputs.kdl";
        };

      services.niri-desk.projects = [
        "home"
        "swan-lake"
        "booking"
        "forcode"
        "zwaansnavel"
      ]
      ++ lib.genList (i: "proj-${toString (i + 6)}") 7;
    };
}
