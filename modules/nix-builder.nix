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

      # Runs hourly, apart from the nightly nix-gc. While /nix is more than
      # 85% used, the roots of CI's MR runs go and everything unrooted is
      # collected; CI's master roots stay. nix_gc_store_over_target says
      # whether /nix is still above.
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
          # positive while /nix is more than 85% used.
          short_kib() {
            df -P -k /nix/store | tail -n 1 | awk '{ print int($2 * 15 / 100) - $4 }'
          }

          short=$(short_kib)
          if (( short > 0 )); then
            echo "/nix is $short KiB short of 15% free; deleting CI's MR roots and collecting garbage"
            CI_GCROOT_DIR=${ciGcrootDir} ci-gcroot prune --mr-max-age-hours 0
            nix-collect-garbage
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
          # HELP nix_gc_store_over_target Whether /nix stayed above 85% used after nix-gc-valve, with CI's MR roots deleted.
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
        inputs.common.nixosModules.ci-builder
      ];

      config = {
        nixos-config.nix.accessTokens = {
          "github.com" = "extra-access-tokens/github.com";
        };

        swanLake.exportMetrics.enable = true;

        # The builders are LXC containers, which see their PVE host's GPUs in
        # sysfs. When an AMD one is runtime-suspended, its hwmon reads fail
        # and btop 1.4.8 segfaults drawing its power in the CPU box.
        home-manager.users.binarin.programs.btop.settings.show_gpu_info = "Off";

        nix.settings.system-features = [
          "big-parallel"
        ];

        # No GC by the daemon in the middle of builds (clan-core's default
        # min-free of 512 MiB): it deletes CI's unrooted paths at random. The
        # nightly nix-gc and the hourly valve below keep /nix in bounds.
        # max-free, also set by clan-core, has no effect with min-free = 0.
        nix.settings.min-free = 0;

        nix.extraOptions = ''
          build-dir = /nix/build
        '';

        # Everything unrooted goes, once a night. srvos collects hourly up to
        # a size (--max-freed), and a size-limited GC deletes in no useful
        # order: it keeps old garbage and removes paths CI still uses.
        nix.gc.dates = lib.mkForce [ "03:30" ];
        nix.gc.randomizedDelaySec = lib.mkForce "15min";
        nix.gc.options = lib.mkForce "";

        # Store deduplication once a week, two hours after the nightly GC
        # can start at the latest; not inline (auto-optimise-store) during
        # builds. A missed run is skipped rather than caught up at boot,
        # where it would start together with the GC that is caught up.
        nix.optimise = {
          automatic = true;
          dates = [ "Sun 06:00" ];
          randomizedDelaySec = "15min";
          persistent = false;
        };
        nix.settings.auto-optimise-store = false;

        # The 85% valve, on its own schedule so that it works whether or not
        # the nightly GC ran.
        systemd.services.nix-gc-valve = {
          description = "Collect CI's MR roots and garbage while /nix is over 85% used";
          startAt = "*:15";
          serviceConfig = {
            Type = "oneshot";
            ExecStart = lib.getExe nixGcValve;
          };
        };

        # CI's GC roots (ci-gcroot): an MR run's roots go after a week, a master
        # slot that no run has replaced for 30 days (a dropped matrix entry)
        # goes too.
        systemd.services.ci-gcroot-prune = {
          description = "Delete expired CI GC roots";
          startAt = "hourly";
          environment.CI_GCROOT_DIR = ciGcrootDir;
          serviceConfig = {
            Type = "oneshot";
            ExecStart = "${lib.getExe ciGcroot} prune --mr-max-age-hours 168";
          };
        };

        # /tmp ages out after a day, not NixOS's 10 (systemd's tmp.conf), so
        # what CI and its tools leave there does not fill /. A rule here wins
        # over tmp.conf's line for /tmp; systemd-tmpfiles-clean runs daily.
        systemd.tmpfiles.rules = [ "q /tmp 1777 root root 1d" ];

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
