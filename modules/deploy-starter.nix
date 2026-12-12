{ self, inputs, ... }:
let
  selfLib = self.lib.self;

  # swan-lake's guest tailnet (its inventory/guest-tailnet.toml): Headscale's
  # URL and its address on the servers VLAN, the tailnet's MagicDNS domain.
  loginServer = "https://headscale.binarin.info";
  headscaleName = "headscale.binarin.info";
  headscaleAddress = "10.142.1.10";
  temporalAddress = "temporal.sl.binarin.info:7233";
in
{
  # An agents' dev box that starts swan-lake's signed deploys (swan-lake's
  # docs/deploy-gitops.md): a second tailscaled, in userspace mode, on
  # swan-lake's guest tailnet as a node tagged tag:deploy-starter, beside
  # the kernel-mode Tailscale (common's userspace-tailnet, swan-lake's
  # ADR-0004); and `temporal`, the stock Temporal CLI with HTTPS_PROXY set
  # to that instance's proxy and Temporal's frontend on the tailnet and the
  # namespace deploy as its defaults. Temporal lets tag:deploy-starter start
  # Deploy workflows only; nothing is deployed until the human approves.
  #
  # The node enrols with the one-time key of the sops binary file
  # secrets/<hostname>/guest-tailnet-preauth-key, made by the owner with
  # tag:deploy-starter; until it is committed, the instance is off and the
  # build warns. Its state is on /persist.
  flake.nixosModules.deploy-starter =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      cfg = config.swanLake.userspaceTailnet;
      hostname = config.networking.hostName;
      keyPath = "secrets/${hostname}/guest-tailnet-preauth-key";

      temporal = pkgs.symlinkJoin {
        name = "temporal-cli-deploy-starter";
        paths = [ pkgs.temporal-cli ];
        nativeBuildInputs = [ pkgs.makeWrapper ];
        postBuild = ''
          wrapProgram $out/bin/temporal \
            --set HTTPS_PROXY ${lib.escapeShellArg cfg.proxyUrl} \
            --set-default TEMPORAL_ADDRESS ${lib.escapeShellArg temporalAddress} \
            --set-default TEMPORAL_NAMESPACE deploy
        '';
      };
    in
    {
      key = "nixos-config.modules.nixos.deploy-starter";
      imports = [ inputs.common.modules.nixos.userspace-tailnet ];

      config = lib.mkMerge [
        {
          swanLake.userspaceTailnet = {
            enable = lib.mkDefault (builtins.pathExists "${self}/${keyPath}");
            name = "sl";
            inherit loginServer;
            tags = [ "tag:deploy-starter" ];
          };
          warnings = lib.optional (
            !cfg.enable
          ) "${hostname}: not on swan-lake's guest tailnet, so no deploy starter, until ${keyPath} is committed (swan-lake's docs/deploy-gitops.md)";
        }

        (lib.mkIf cfg.enable {
          swanLake.userspaceTailnet.authKeyFile = config.sops.secrets.guest-tailnet-preauth-key.path;
          sops.secrets.guest-tailnet-preauth-key = {
            # A default, which the check's stand-in replaces without
            # reading the committed file.
            sopsFile = lib.mkDefault (selfLib.file' keyPath);
            format = "binary";
          };

          # Headscale's name at its address, whatever DNS says, as
          # swan-lake's nodes have it.
          networking.hosts.${headscaleAddress} = [ headscaleName ];

          impermanence.persist.directories = [
            {
              directory = "/var/lib/tailscale-${cfg.name}";
              user = "tailscaled-${cfg.name}";
              group = "tailscaled-${cfg.name}";
              mode = "0700";
            }
          ];

          environment.systemPackages = [ temporal ];
        })
      ];
    };

  perSystem =
    { pkgs, lib, ... }:
    let
      # The dev box with a stand-in for its one-time key.
      devBox =
        (self.nixosConfigurations.claude-nixos-config.extendModules {
          modules = [
            {
              swanLake.userspaceTailnet.enable = lib.mkForce true;
              sops.secrets.guest-tailnet-preauth-key.sopsFile = lib.mkForce (
                pkgs.writeText "deploy-starter-check-preauth-key" ""
              );
              sops.validateSopsFiles = false;
            }
          ];
        }).config;
      instance = devBox.swanLake.userspaceTailnet;
      temporal = lib.findFirst (
        p: (p.name or "") == "temporal-cli-deploy-starter"
      ) null devBox.environment.systemPackages;
      failures =
        lib.optional (
          instance.name != "sl"
          || instance.tags != [ "tag:deploy-starter" ]
          || instance.loginServer != loginServer
          || instance.authKeyFile != devBox.sops.secrets.guest-tailnet-preauth-key.path
          || instance.port == devBox.services.tailscale.port
        ) "the instance: ${builtins.toJSON { inherit (instance) name tags loginServer authKeyFile port; }}"
        ++ lib.optional (!devBox.services.tailscale.enable) "the kernel-mode Tailscale is off"
        ++ lib.optional (
          devBox.networking.hosts.${headscaleAddress} or [ ] != [ headscaleName ]
        ) "Headscale's hosts entry"
        ++ lib.optional (
          !lib.elem "/var/lib/tailscale-sl" (map (d: d.directory or d) devBox.impermanence.persist.directories)
        ) "the instance's state is not persisted"
        ++ lib.optional (temporal == null) "no temporal CLI";
    in
    {
      ciMatrixSystems = [ "test-deploy-starter" ];

      # The dev box as a deploy starter, with a stand-in key: its system
      # evaluates, its instance is tagged tag:deploy-starter, and
      # `temporal` has the proxy and the deploy namespace in its
      # environment.
      tests.deploy-starter =
        assert lib.assertMsg (failures == [ ]) "deploy-starter: ${lib.concatStringsSep "; " failures}";
        # The whole system evaluates with the instance on.
        assert builtins.isString devBox.system.build.toplevel.drvPath;
        pkgs.runCommand "deploy-starter" { } ''
          wrapper=${temporal}/bin/temporal
          grep -qxF "export HTTPS_PROXY='${instance.proxyUrl}'" "$wrapper"
          grep -qF "TEMPORAL_ADDRESS=\''${TEMPORAL_ADDRESS-'${temporalAddress}'}" "$wrapper"
          grep -qF "TEMPORAL_NAMESPACE=\''${TEMPORAL_NAMESPACE-'deploy'}" "$wrapper"
          "$wrapper" --version
          touch $out
        '';
    };
}
