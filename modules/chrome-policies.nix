{ self, ... }:
{
  flake.modules.generic.chrome-policies =
    { lib, ... }:
    {
      key = "nixos-config.modules.generic.chrome-policies";
      config.programs.chromium.extraOpts = {
        ExternalProtocolDialogShowAlwaysOpenCheckbox = true;
        # Memory Saver: discard inactive tabs. Chrome judges memory pressure
        # host-wide, so under a cgroup cap it would otherwise never discard and
        # just gets throttled.
        HighEfficiencyModeEnabled = true;
        URLAllowlist = [
          "org-protocol://*"
          "bmeeting://*"
        ];
      };
    };
}
