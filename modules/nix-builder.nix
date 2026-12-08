{
  self,
  inputs,
  ...
}:
{
  flake.nixosModules.nix-builder =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      key = "nixos-config.modules.nixos.nix-builder";
      imports = [
        "${inputs.srvos}/nixos/roles/nix-remote-builder.nix"

        self.nixosModules.impure-nix-setup
      ];

      config = {
        nixos-config.nix.accessTokens = {
          "github.com" = "extra-access-tokens/github.com";
        };

        nixos-config.export-metrics.enable = true;

        nix.settings.system-features = [
          "big-parallel"
        ];

        nix.extraOptions = ''
          build-dir = /nix/build
        '';

        # srvos frees up to 128 GiB free on /nix, more than these builders
        # have, so every hourly run evicts CI paths. Instead free only until
        # /nix is at most 85% used: 15% of its size minus what is available.
        # When that is not positive, nix-collect-garbage clamps it to 0 and
        # deletes no store paths.
        nix.gc.options = lib.mkForce ''--max-freed "$((1024 * $(df -P -k /nix/store | tail -n 1 | ${pkgs.gawk}/bin/awk '{ print int($2 * 15 / 100) - $4 }')))"'';

        # Builder access stays restricted: no universal login keys and no
        # unrestricted default principal.
        swanLake.sshTrust.accounts.nix-remote-builder = {
          trustedLoginKeys = false;
          includeDefaultPrincipal = false;
          extraPrincipals =
            lib.forEach
              [
                "nix-remote-builder"
                "binarin"
                "root"
              ]
              (name: {
                inherit name;
                options = ''restrict,command="nix-daemon --stdio"'';
              });
        };
        roles.nix-remote-builder.schedulerPublicKeys = [ ];
      };
    };
}
