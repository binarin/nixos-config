{ inputs, ... }:
{
  # common's use-nix-cache, with the niks3 cache on garage as its upstream.
  flake.nixosModules.use-nix-cache = {
    key = "nixos-config.modules.nixos.use-nix-cache";
    imports = [ inputs.common.nixosModules.use-nix-cache ];
    swanLake.personalNixCache = {
      tsnetHost = "niks3-storage.lynx-lizard.ts.net";
      homeNetUrl = "https://niks3-storage.home.binarin.info";
      publicKey = "binarin-niks3-cache-1:m3JYEypT3iWb02SzKOgIwdqEyDLXk1XO4UTVYFTQWxM=";
    };
  };
}
