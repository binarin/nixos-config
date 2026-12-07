{ inputs, ... }:
{
  # common's monitored, pushing to the home network's VictoriaMetrics.
  flake.nixosModules.monitored = {
    key = "nixos-config.modules.nixos.monitored";
    imports = [ inputs.common.nixosModules.monitored ];
    swanLake.exportMetrics.remoteWriteUrl = "http://192.168.2.2:8428/api/v1/write";
  };
}
