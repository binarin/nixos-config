{
  inputs,
  ...
}:
{
  imports = [
    inputs.home-manager.flakeModules.home-manager
  ];

  flake.nixosModules.home-manager =
    {
      specialArgs,
      self',
      inputs',
      lib,
      pkgs,
      ...
    }:
    {
      key = "nixos-config.modules.nixos.home-manager";

      imports = [ inputs.home-manager.nixosModules.home-manager ];

      config = {
        home-manager.sharedModules = [
          inputs.common.homeModules.local-checkout-links
          inputs.common.homeModules.osc-copy
          inputs.common.homeModules.home-misc
        ];
        home-manager.extraSpecialArgs = specialArgs // {
          inherit self' inputs';
        };
        home-manager.useGlobalPkgs = true;
        home-manager.backupCommand = lib.getExe pkgs.trash-cli;
      };
    };
}
