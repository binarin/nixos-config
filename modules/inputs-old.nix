{ inputs, ... }:
{
  imports = [ inputs.flake-parts.flakeModules.modules ];

  flake.modules = { };

  # Only x86_64-linux: common's package sets exist for it alone, and no
  # aarch64 host is in use. Adding a system needs common support for it first.
  systems = [ "x86_64-linux" ];
}
