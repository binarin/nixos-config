{ self, inputs, ... }:
let
  selfLib = self.lib.self;
in
{
  flake.nixosModules.microsoft-surface =
    { pkgs, ... }:
    {
      key = "nixos-config.modules.nixos.microsoft-surface";
      imports = [
        inputs.nixos-hardware.nixosModules.microsoft-surface-pro-intel
      ];

      # The stable surface kernel runs ahead of what ZFS supports.
      hardware.microsoft-surface.kernelVersion = "longterm";
    };
}
