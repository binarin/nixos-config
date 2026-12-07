{ inputs, ... }:
{
  # common's git, with this repo's Forgejo for the fj: alias.
  flake.homeModules.git = {
    key = "nixos-config.modules.home.git";
    imports = [ inputs.common.homeModules.git ];
    swanLake.git.forgejoHost = "forgejo.lynx-lizard.ts.net";
  };
}
