{ self, ... }:
{
  # kanshi sets output positions and scales per desk; a machine lists its
  # desks in services.kanshi.settings, each running niri-place-workspaces.
  flake.homeModules.niri-kanshi =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      placeWorkspaces = self.packages.${pkgs.stdenv.hostPlatform.system}.niri-place-workspaces;
    in
    {
      key = "nixos-config.modules.home.niri-kanshi";

      services.kanshi.enable = true;

      # A niri config reload re-applies niri's own output settings over
      # kanshi's; this re-applies kanshi when that changed the outputs.
      systemd.user.services.niri-kanshi-watch = {
        Unit = {
          Description = "Re-apply kanshi after niri config reloads";
          PartOf = [ config.services.kanshi.systemdTarget ];
          After = [
            config.services.kanshi.systemdTarget
            "kanshi.service"
          ];
        };
        Service = {
          ExecStart = "${lib.getExe placeWorkspaces} --watch";
          Restart = "always";
          RestartSec = 5;
        };
        Install.WantedBy = [ config.services.kanshi.systemdTarget ];
      };
    };
}
