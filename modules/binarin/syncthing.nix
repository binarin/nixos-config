{ self, ... }:
{
  # This repo's settings for common's syncthing: the GUI password from sops and
  # the devices and folders. Import it beside that module (not as a wrapper,
  # which would reorder the merged impermanence lists).
  flake.homeModules.syncthing-local =
    { config, ... }:
    {
      key = "nixos-config.modules.home.syncthing-local";

      imports = [ self.homeModules.sops ];

      sops.secrets."syncthing-ui-password" = { };

      services.syncthing = {
        guiCredentials.passwordFile = config.sops.secrets."syncthing-ui-password".path;
        settings = {
          devices = {
            pixel8.id = "ROLQIQ6-OEAMVJA-KRM4IDA-KOGUXR6-RZW3LRR-C6VZSAF-LZL5ZEV-PWAQTQL";
          };
          folders = {
            "/home/binarin/Music" = {
              id = "demandred-music";
              devices = [ "pixel8" ];
            };
          };
        };
      };
    };
}
