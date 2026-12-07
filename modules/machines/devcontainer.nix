{
  self,
  inputs,
  ...
}:
{
  flake.nixosConfigurations.devcontainer = inputs.nixpkgs.lib.nixosSystem {
    # system = "x86_64-linux";
    pkgs = self.lib.nixpkgs;
    specialArgs.inventoryHostName = "devcontainer";
    modules = [
      self.nixosModules.devcontainer-configuration
    ];
  };

  flake.nixosModules.devcontainer-configuration =
    {
      lib,
      ...
    }:
    {
      key = "nixos-config.modules.nixos.devcontainer-configuration";
      imports = [
        self.nixosModules.baseline
        self.nixosModules.impermanence
        inputs.common.nixosModules.ai-tools
        {
          home-manager.users.binarin.imports = [
            inputs.common.homeModules.ai-tools
            self.homeModules.pi-agent-config
          ];
        }
      ];

      config = {
        swanLake.exportMetrics.enable = false;
        boot.isContainer = true;

        console.enable = true;
        security.sudo.enable = lib.mkForce false;

        networking.useNetworkd = true;
        networking.useHostResolvConf = false;

        services.getty.autologinUser = "binarin";

        nix.extraOptions = ''
          experimental-features = nix-command flakes
        '';

        networking.hostName = "devcontainer";

        system.stateVersion = "25.05";
      };
    };
}
