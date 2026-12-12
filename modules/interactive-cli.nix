{ self, ... }:
{
  # This repo's settings for common's interactive-cli: import it beside that
  # module (not as a wrapper, which would reorder the merged lists). Adds the
  # ssh hosts and deploy-rs from this flake's deploy-rs input.
  flake.homeModules.interactive-cli-local =
    { pkgs, ... }:
    {
      key = "nixos-config.modules.home.interactive-cli-local";
      imports = [ self.homeModules.binarin-ssh ];
      swanLake.interactiveCli.deployRsPackage = (self.lib.deployRsFor pkgs).deploy-rs;
    };
}
