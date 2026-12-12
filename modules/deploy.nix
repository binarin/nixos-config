{
  self,
  inputs,
  lib,
  ...
}:
let
  self = inputs.self;
  system = "x86_64-linux";

  deployRs = self.lib.deployRsFor (self.lib.pkgsFor system);

in
{
  flake = {
    options.deploy.nodes = lib.mkOption {
      type = with lib.types; lazyAttrsOf raw;
    };
    config = {
      lib.deploy-nixos = deployRs.lib.activate.nixos;
      lib.deploy-home-manager = deployRs.lib.activate.home-manager;

      # This is highly advised, and will prevent many possible mistakes
      perSystem =
        { system, ... }:
        {
          checks = self.lib.pkgsFor system.deploy-rs.lib.deployChecks self.deploy;
        };
    };
  };
}
