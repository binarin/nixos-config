{ ... }:
{
  flake.clan.modules.forgejo-runner =
    { lib, ... }:
    let
      registerUnitOf = ident: "forgejo-register-${ident}";
      daemonUnitOf = ident: "forgejo-runner-${ident}";

      # One runner-role machine's settings -> flat list of runner descriptors.
      runnersForMachine =
        instanceName: machine: settings:
        let
          mkRunner =
            suffix: displayName: labels: evalOnly:
            let
              ident = "${instanceName}-${machine}-${suffix}";
            in
            {
              inherit
                ident
                displayName
                labels
                evalOnly
                ;
              genName = daemonUnitOf ident;
              inherit (settings) url;
            };
        in
        map (
          idx:
          mkRunner (toString idx) (
            if idx == 1 then machine else "${machine}-${toString idx}"
          ) settings.labels false
        ) (lib.range 1 settings.count)
        ++ lib.optional settings.evalRunner.enable (
          mkRunner "eval" "${machine}-eval" [ "nix-eval:host" ] true
        );

      # All runners across all runner-role machines of one instance (server view).
      runnersForInstance =
        instanceName: roles:
        lib.concatLists (
          lib.mapAttrsToList (machine: m: runnersForMachine instanceName machine m.settings) (
            roles.runner.machines or { }
          )
        );
    in
    {
      _class = "clan.service";
      manifest.name = "nixos-config-forgejo-runner";
      manifest.description = "Provision owner-scoped Forgejo Actions runners via the shared-secret (idempotent) registration flow";
      manifest.readme = ''
        A Forgejo host (`server` role) pre-registers the numbered runners and
        optional `-eval` runner for each `runner`-role machine using
        `forgejo-cli actions register --secret-file … --scope <owner>`,
        idempotent because the runner UUID is derived from the
        secret. Each builder host (`runner` role) runs `forgejo-runner daemon`
        directly with that UUID + shared secret — no registration-token exchange,
        no `.runner` file, nothing deprecated. The secret is one `share = true`
        clan-vars generator per runner (declared in `perMachine`), decrypted by
        both the forgejo host and the owning builder. Register oneshots are
        serialized across all instances because Forgejo's sqlite DB is single-writer.
      '';

      # ---------------- runner role: builder host ----------------
      roles.runner = {
        description = "A builder host running one or more forgejo-runner daemons, authenticating with a pre-registered shared secret.";
        interface =
          { lib, ... }:
          {
            options = {
              count = lib.mkOption {
                type = lib.types.ints.positive;
                default = 1;
                description = "Number of numbered forgejo-runner daemon instances on this host.";
              };
              evalRunner.enable = lib.mkEnableOption "an additional capacity-one runner selected only by nix-eval";
              labels = lib.mkOption {
                type = lib.types.listOf lib.types.str;
                default = [ "native:host" ];
                description = "Runner labels; jobs select runners via runs-on.";
              };
              url = lib.mkOption {
                type = lib.types.str;
                default = "https://forgejo.lynx-lizard.ts.net";
                description = "Forgejo instance URL the daemon connects to.";
              };
              hostPackages = lib.mkOption {
                type = lib.types.listOf lib.types.raw;
                default = [ ];
                description = "Extra packages placed on PATH for host-execution jobs (added to a base toolset).";
              };
              environment = lib.mkOption {
                type = lib.types.attrsOf lib.types.str;
                default = { };
                description = "Extra environment of each daemon; host-execution jobs inherit the daemon's environment.";
              };
              supplementaryGroups = lib.mkOption {
                type = lib.types.listOf lib.types.str;
                default = [ "podman" ];
                description = "Supplementary groups for each daemon (e.g. podman, nix-access-tokens).";
              };
            };
          };

        perInstance =
          { instanceName, settings, ... }:
          {
            nixosModule =
              {
                config,
                lib,
                pkgs,
                ...
              }:
              let
                machine = config.networking.hostName;
                runners = runnersForMachine instanceName machine settings;

                baseTools = with pkgs; [
                  bash
                  coreutils
                  curl
                  util-linux
                  bleeding.forgejo-cli
                  gawk
                  gitMinimal
                  git-crypt
                  gnused
                  jq
                  just
                  nix
                  nodejs
                  wget
                  podman
                  s3cmd
                ];

                determinateNixFlake = builtins.getFlake "github:DeterminateSystems/nix-src/c767ae7a4446ed6ab469bd44b3850ea11bb91bb2";
                determinateNix = determinateNixFlake.packages.${pkgs.stdenv.hostPlatform.system}.nix;
                # Expose only the alias, leaving the stock nix on PATH and its daemon in place.
                determinateNixClient =
                  assert lib.assertMsg (
                    determinateNix.outPath == "/nix/store/0g47q8322lpyygni5i04z4ax7hn9sa85-determinate-nix-3.25.0"
                  ) "The eval runner requires the official x86_64-linux Determinate Nix 3.25.0 package output";
                  pkgs.writeShellScriptBin "determinate-nix" ''
                    exec ${lib.getExe' determinateNix "nix"} "$@"
                  '';

                stateDirOf = r: "/var/lib/${instanceName}/${r.displayName}";
                # The daemon's TMPDIR, inherited by every job it runs: job
                # temp files (nix develop's nix-shell.*, which it never
                # removes, and anything a killed job leaves) stay off /tmp.
                tmpDirOf = r: "${stateDirOf r}/tmp";

                mkDaemon =
                  r:
                  let
                    secretPath = config.clan.core.vars.generators.${r.genName}.files.secret.path;
                    labelArgs = lib.concatMapStringsSep " " (l: "--label ${lib.escapeShellArg l}") r.labels;
                    baseConfig = (pkgs.formats.yaml { }).generate "forgejo-runner-${r.ident}.yaml" {
                      log.level = "info";
                      runner = {
                        file = "/var/lib/${instanceName}/${r.displayName}/.runner";
                        capacity = 1;
                      };
                      cache = {
                        enabled = true;
                        # Each daemon gets its own bbolt database; a shared
                        # one only opens in the first daemon, the rest sit
                        # out bolt's 5s lock timeout with caching disabled.
                        dir = "/var/lib/${instanceName}/${r.displayName}/actcache";
                      };
                      # Action-cache git clones must be private to the process:
                      # runner 13.2 fetches actions with `git fetch --depth=1`
                      # and its cache lock (act/common/git.cloneLock) is an
                      # in-memory mutex, so daemons sharing $HOME/.cache/act
                      # corrupt each other's shallow files. See
                      # todo/forgejo-runner-action-cache-race.org.
                      host.workdir_parent = "/var/lib/${instanceName}/${r.displayName}/act";
                    };
                    # Capacity is 1, so before the daemon starts none of its
                    # jobs runs: empty its TMPDIR and remove the job
                    # directories (16 hex digits, act/run_context.go) that a
                    # killed daemon left under act/. The action clones in
                    # act/<2 hex digits>/, act/tool_cache, actcache, the
                    # gcroots and $HOME/.cache stay. chmod first: a job may
                    # leave read-only trees (copies from the store). What
                    # cannot be removed (a container's root-owned files) is
                    # reported and left, so that the daemon still starts.
                    cleanScript = pkgs.writeShellScript "forgejo-runner-${r.ident}-clean" ''
                      set -euo pipefail
                      shopt -s nullglob
                      remove() {
                        chmod -R u+w -- "$1" 2>/dev/null || true
                        rm -rf -- "$1" || echo "could not remove all of $1" >&2
                      }
                      for job in ${stateDirOf r}/act/*/; do
                        job=''${job%/}
                        if [[ ''${job##*/} =~ ^[0-9a-f]{16}$ ]]; then
                          remove "$job"
                        fi
                      done
                      if [[ -e ${tmpDirOf r} ]]; then
                        remove ${tmpDirOf r}
                      fi
                      mkdir -p -- ${tmpDirOf r}
                      chmod 0700 -- ${tmpDirOf r}
                    '';
                    startScript = pkgs.writeShellScript "forgejo-runner-${r.ident}-start" ''
                      set -euo pipefail
                      secret=$(cat "$CREDENTIALS_DIRECTORY/token")
                      hex=$(printf '%s' "''${secret:0:16}" | od -An -tx1 | tr -d ' \n')
                      uuid="''${hex:0:8}-''${hex:8:4}-''${hex:12:4}-''${hex:16:4}-''${hex:20:12}"
                      exec ${lib.getExe pkgs.forgejo-runner} daemon \
                        --config ${baseConfig} \
                        --url ${lib.escapeShellArg r.url} \
                        --uuid "$uuid" \
                        --token-url "file:$CREDENTIALS_DIRECTORY/token" \
                        ${labelArgs}
                    '';
                  in
                  lib.nameValuePair (daemonUnitOf r.ident) {
                    description = "Forgejo Actions runner ${r.displayName}";
                    # forgejo.lynx-lizard.ts.net resolves via tailscale MagicDNS,
                    # so wait for tailscaled or the first Declare fails on DNS
                    # (and declare only happens at daemon startup).
                    wants = [
                      "network-online.target"
                      "tailscaled.service"
                    ];
                    after = [
                      "network-online.target"
                      "tailscaled.service"
                      "podman.socket"
                    ];
                    wantedBy = [ "multi-user.target" ];
                    environment = {
                      # HOME/USER/SHELL now come from the real user's passwd entry
                      # (see users.users.${instanceName}); unset XDG bases default to
                      # $HOME/.cache and $HOME/.config. NB: this does not reach tools
                      # run inside Bazel action sandboxes — those need --action_env.
                      DOCKER_HOST = "unix:///run/podman/podman.sock";
                      TMPDIR = tmpDirOf r;
                    }
                    // settings.environment;
                    path = [
                      pkgs.coreutils
                    ]
                    ++ baseTools
                    ++ settings.hostPackages
                    ++ lib.optional r.evalOnly determinateNixClient;
                    serviceConfig = {
                      Type = "simple";
                      User = instanceName;
                      Group = instanceName;
                      StateDirectory = "${instanceName}/${r.displayName}";
                      WorkingDirectory = "/var/lib/${instanceName}/${r.displayName}";
                      SupplementaryGroups = settings.supplementaryGroups;
                      LoadCredential = [ "token:${secretPath}" ];
                      ExecStartPre = cleanScript;
                      ExecStart = startScript;
                      Restart = "on-failure";
                      RestartSec = 5;
                    }
                    # Limits cover this daemon and its job processes, not the Nix daemon.
                    // lib.optionalAttrs r.evalOnly {
                      MemoryHigh = "12G";
                      MemoryMax = "16G";
                    };
                  };
              in
              {
                virtualisation.podman.enable = true;

                nix.settings.trusted-users = [ instanceName ];

                users.groups.${instanceName} = { };
                users.users.${instanceName} = {
                  isSystemUser = true;
                  group = instanceName;
                  home = "/var/lib/${instanceName}";
                  createHome = true;
                  shell = pkgs.bashInteractive;
                  description = "Forgejo Actions runner (${instanceName})";
                };

                systemd.tmpfiles.rules = [
                  "d /var/lib/${instanceName} 0750 ${instanceName} ${instanceName} -"
                ]
                # Ages out what a long-running daemon's jobs leave in its
                # TMPDIR; ExecStartPre creates the directory.
                ++ map (r: "e ${tmpDirOf r} - - - 1d") runners;

                systemd.services = lib.listToAttrs (map mkDaemon runners);
              };
          };
      };

      # ---------------- server role: forgejo host ----------------
      roles.server = {
        description = "The Forgejo host: idempotently registers every runner via the shared-secret flow.";
        interface =
          { lib, ... }:
          {
            options.scope = lib.mkOption {
              type = lib.types.str;
              default = "binarin";
              description = "Owner scope for registration ({owner} or {owner}/{repo}); empty = global.";
            };
          };

        perInstance =
          {
            instanceName,
            settings,
            roles,
            ...
          }:
          {
            nixosModule =
              {
                config,
                lib,
                pkgs,
                ...
              }:
              let
                fcfg = config.services.forgejo;
                # `actions register` only exists when the executable FILE is named
                # `forgejo-cli` (os.Executable basename). Copy the wrapped ELF.
                # NB: this is the forgejo SERVER binary in forgejo-cli mode — NOT the
                # unrelated `pkgs.forgejo-cli` (0.5.0) API client used in job toolsets.
                forgejoServerCli = pkgs.runCommandLocal "forgejo-server-cli-${fcfg.package.version}" { } ''
                  mkdir -p $out/bin
                  test -x ${fcfg.package}/bin/.forgejo-wrapped \
                    || { echo "expected ${fcfg.package}/bin/.forgejo-wrapped (nixpkgs wrapProgram layout changed)"; exit 1; }
                  cp ${fcfg.package}/bin/.forgejo-wrapped $out/bin/forgejo-cli
                  chmod +x $out/bin/forgejo-cli
                '';
                runners = runnersForInstance instanceName roles;

                mkRegister =
                  r:
                  let
                    secretPath = config.clan.core.vars.generators.${r.genName}.files.secret.path;
                    # The daemon strips the `:schema` suffix from `--label`
                    # when declaring itself (e.g. `native:host` -> agent label
                    # `native`), and scheduling does exact matching against
                    # `runs-on`. Register the same name-only labels, or every
                    # forgejo-server restart resets runners to `native:host`
                    # and they stop matching `runs-on: native` until their
                    # daemon happens to restart and re-declare.
                    declareLabels = map (l: lib.head (lib.splitString ":" l)) r.labels;
                    regScript = pkgs.writeShellScript "forgejo-register-${r.ident}" ''
                      set -euo pipefail
                      exec ${forgejoServerCli}/bin/forgejo-cli actions register \
                        --secret-file "$CREDENTIALS_DIRECTORY/token" \
                        --scope ${lib.escapeShellArg settings.scope} \
                        --name ${lib.escapeShellArg r.displayName} \
                        --labels ${lib.escapeShellArg (lib.concatStringsSep "," declareLabels)}
                    '';
                  in
                  lib.nameValuePair (registerUnitOf r.ident) {
                    description = "Register Forgejo runner ${r.displayName} (scope ${settings.scope})";
                    wantedBy = [ "multi-user.target" ];
                    requires = [ "forgejo.service" ];
                    after = [ "forgejo.service" ];
                    path = with pkgs; [
                      coreutils
                      gitMinimal
                      openssh
                      gzip
                    ];
                    environment = {
                      FORGEJO_WORK_DIR = fcfg.stateDir;
                      FORGEJO_CUSTOM = fcfg.customDir;
                    };
                    serviceConfig = {
                      Type = "oneshot";
                      RemainAfterExit = true;
                      Restart = "on-failure";
                      RestartSec = 5;
                      User = fcfg.user;
                      Group = fcfg.group;
                      LoadCredential = [ "token:${secretPath}" ];
                      ExecStart = regScript;
                    };
                  };
              in
              {
                systemd.services = lib.listToAttrs (map mkRegister runners);
              };
          };
      };

      # ---------------- shared secrets + register serialization ----------------
      perMachine =
        { instances, machine, ... }:
        {
          nixosModule =
            { lib, pkgs, ... }:
            let
              isServer = builtins.elem "server" machine.roles;

              # Every runner across every instance (server view).
              allRunners = lib.concatLists (
                lib.mapAttrsToList (instanceName: inst: runnersForInstance instanceName inst.roles) instances
              );
              # This machine's own runners across every instance (runner view).
              myRunners = lib.concatLists (
                lib.mapAttrsToList (
                  instanceName: inst:
                  let
                    m = inst.roles.runner.machines.${machine.name} or null;
                  in
                  if m == null then [ ] else runnersForMachine instanceName machine.name m.settings
                ) instances
              );

              baseGen = {
                share = true;
                runtimeInputs = [ pkgs.openssl ];
                # tr -d strips the trailing newline so the 40-hex secret is exact.
                script = "openssl rand -hex 20 | tr -d '\\n' > $out/secret";
              };
              serverGen =
                r:
                lib.nameValuePair r.genName (
                  baseGen
                  // {
                    files.secret = {
                      secret = true;
                      deploy = true;
                      restartUnits = [ "${registerUnitOf r.ident}.service" ];
                    };
                  }
                );
              clientGen =
                r:
                lib.nameValuePair r.genName (
                  baseGen
                  // {
                    files.secret = {
                      secret = true;
                      deploy = true;
                      restartUnits = [ "${daemonUnitOf r.ident}.service" ];
                    };
                  }
                );

              # Serialize register oneshots (sqlite single-writer) without changing
              # existing predecessors: numbered runners first, then eval runners.
              orderedIdents = map (r: r.ident) (
                lib.sort (a: b: if a.evalOnly == b.evalOnly then a.ident < b.ident else !a.evalOnly) allRunners
              );
              serialAfter = lib.listToAttrs (
                lib.imap0 (
                  i: ident:
                  lib.nameValuePair (registerUnitOf ident) {
                    after = lib.optional (i > 0) "${registerUnitOf (lib.elemAt orderedIdents (i - 1))}.service";
                  }
                ) orderedIdents
              );
            in
            {
              clan.core.vars.generators = lib.listToAttrs (
                (lib.optionals isServer (map serverGen allRunners)) ++ (map clientGen myRunners)
              );
              systemd.services = lib.optionalAttrs isServer serialAfter;
            };
        };
    };
}
