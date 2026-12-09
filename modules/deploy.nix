{
  self,
  inputs,
  lib,
  ...
}:
let
  self = inputs.self;
  system = "x86_64-linux";

  deployPkgs = self.lib.pkgsFor system;

in
{
  flake = {
    options.deploy.nodes = lib.mkOption {
      type = with lib.types; lazyAttrsOf raw;
    };
    config = {
      lib.deploy-nixos = deployPkgs.deploy-rs.lib.activate.nixos;
      lib.deploy-home-manager = deployPkgs.deploy-rs.lib.activate.home-manager;

      # This is highly advised, and will prevent many possible mistakes
      perSystem =
        { system, ... }:
        {
          checks = self.lib.pkgsFor system.deploy-rs.lib.deployChecks self.deploy;
        };
    };
  };
}
