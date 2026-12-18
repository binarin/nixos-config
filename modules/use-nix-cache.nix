{ inputs, ... }:
{
  # The public Nix cache that master CI fills through swan-lake's niks3-cache
  # (.forgejo/workflows/cache.yaml), read from its Worker, before
  # cache.nixos.org and with build fallback (common's personal-nix-cache).
  flake.nixosModules.use-nix-cache = {
    key = "nixos-config.modules.nixos.use-nix-cache";
    imports = [ inputs.common.nixosModules.personal-nix-cache ];
    swanLake.publicNixCache.publicKey = "binarin-swan-lake-nix-cache-1:LfnuW4y71r2/IOYIPL3NeLATsFPaiK+iWzZK8n5NE3M=";
  };
}
