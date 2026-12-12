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
    let
      # Where ci-gcroot, run by the forgejo-runner jobs, keeps CI's GC roots:
      # $HOME/gcroots of the runner user.
      ciGcrootDir = "/var/lib/forgejo-runner/gcroots";
      ciGcroot = self.packages.${pkgs.stdenv.hostPlatform.system}.ci-gcroot;

      # Runs after each nix-gc. When GC alone could not bring /nix down to
      # 85% used, the roots of CI's MR runs go and GC runs again; CI's master
      # roots stay. nix_gc_store_over_target says whether /nix is still above.
      nixGcValve = pkgs.writeShellApplication {
        name = "nix-gc-valve";
        runtimeInputs = [
          pkgs.coreutils
          pkgs.gawk
          config.nix.package.out
          ciGcroot
        ];
        text = ''
          # KiB by which the free space on /nix is short of 15% of its size:
          # positive while /nix is more than 85% used, as in nix.gc.options.
          short_kib() {
            df -P -k /nix/store | tail -n 1 | awk '{ print int($2 * 15 / 100) - $4 }'
          }

          short=$(short_kib)
          if (( short > 0 )); then
            echo "/nix is $short KiB short of 15% free after GC; deleting CI's MR roots and collecting again"
            CI_GCROOT_DIR=${ciGcrootDir} ci-gcroot prune --mr-max-age-hours 0
            nix-collect-garbage --max-freed "$((1024 * $(short_kib)))"
            short=$(short_kib)
          fi
          over=0
          if (( short > 0 )); then
            over=1
            echo "/nix is still $short KiB short of 15% free" >&2
          fi

          textfile=${config.swanLake.exportMetrics.textfileDirectory}/nix-gc.prom
          tmp=$(mktemp "$textfile.XXXXXX")
          cat >"$tmp" <<EOF
          # HELP nix_gc_store_over_target Whether /nix stayed above 85% used after nix-gc, with CI's MR roots deleted.
          # TYPE nix_gc_store_over_target gauge
          nix_gc_store_over_target $over
          EOF
          chmod 0644 "$tmp"
          mv "$tmp" "$textfile"
        '';
      };
    in
    {
      key = "nixos-config.modules.nixos.nix-builder";
      imports = [
        "${inputs.srvos}/nixos/roles/nix-remote-builder.nix"

        inputs.common.nixosModules.impure-nix-setup
      ];

      config = {
        nixos-config.nix.accessTokens = {
          "github.com" = "extra-access-tokens/github.com";
        };

        swanLake.exportMetrics.enable = true;

        nix.settings.system-features = [
          "big-parallel"
        ];

        # No GC by the daemon in the middle of builds (clan-core's default
        # min-free of 512 MiB): it deletes CI's unrooted paths at random. The
        # hourly nix-gc and its valve below keep /nix in bounds. max-free,
        # also set by clan-core, has no effect with min-free = 0.
        nix.settings.min-free = 0;

        nix.extraOptions = ''
          build-dir = /nix/build
        '';

        # srvos frees up to 128 GiB free on /nix, more than these builders
        # have, so every hourly run evicts CI paths. Instead free only until
        # /nix is at most 85% used: 15% of its size minus what is available.
        # When that is not positive, nix-collect-garbage clamps it to 0 and
        # deletes no store paths.
        nix.gc.options = lib.mkForce ''--max-freed "$((1024 * $(df -P -k /nix/store | tail -n 1 | ${pkgs.gawk}/bin/awk '{ print int($2 * 15 / 100) - $4 }')))"'';
        systemd.services.nix-gc.postStart = lib.getExe nixGcValve;

        # CI's GC roots (ci-gcroot): an MR run's roots go after a day, a master
        # slot that no run has replaced for 30 days (a dropped matrix entry)
        # goes too.
        systemd.services.ci-gcroot-prune = {
          description = "Delete expired CI GC roots";
          startAt = "hourly";
          environment.CI_GCROOT_DIR = ciGcrootDir;
          serviceConfig = {
            Type = "oneshot";
            ExecStart = "${lib.getExe ciGcroot} prune";
          };
        };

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
