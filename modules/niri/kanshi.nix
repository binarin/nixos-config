{
  # kanshi sets output positions and scales per desk; a machine lists its
  # desks in services.kanshi.settings, each running `niri-desk desk`. The
  # niri-desk daemon (imported by homeModules.niri) places the workspaces and
  # re-applies kanshi when a niri config reload changed the outputs.
  flake.homeModules.niri-kanshi = {
    key = "nixos-config.modules.home.niri-kanshi";

    services.kanshi.enable = true;
  };
}
