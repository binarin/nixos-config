{ inputs, ... }:
{
  # systemModules/systemConfigs and the system-manager stack (bentos, bubuntu
  # and their parts) come from common; they read inputs.system-manager from here.
  imports = [
    # bootstrap: drop after common relock
    (inputs.common.flakeModules.system-manager or { })
  ];
}
