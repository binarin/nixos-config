{
  self,
  inputs,
  config,
  lib,
  ...
}:
let
  flakeConfig = config;
in
{
  flake.deploy.nodes.forgejo = {
    hostname = config.inventory.ipAllocation."forgejo".home.primary.address;
    profiles.system = {
      sshUser = "root";
      path = self.lib.deploy-nixos self.nixosConfigurations.forgejo;
    };
  };

  clan.inventory.machines.forgejo = {
    deploy.targetHost = flakeConfig.inventory.ipAllocation.forgejo.home.primary.address;
  };

  clan.machines.forgejo = {
    imports = [
      self.nixosModules.forgejo-configuration
    ];
    nixpkgs.pkgs = self.lib.nixpkgs;
  };

  clan.inventory.instances.forgejo-runner = {
    module = {
      input = "self";
      name = "forgejo-runner";
    };
    roles.server.machines.forgejo.settings.scope = "binarin";
  };

  perSystem =
    { pkgs, ... }:
    let
      forgejo = self.nixosConfigurations.forgejo.config;
      caddy = forgejo.services.caddy;
      failures =
        lib.optional (!caddy.enable) "Caddy is off"
        ++ lib.optional (
          lib.attrNames caddy.virtualHosts != [ "forgejo.lynx-lizard.ts.net" ]
          || caddy.virtualHosts."forgejo.lynx-lizard.ts.net".listenAddresses != [ "192.168.2.3" ]
        ) "Caddy's sites are ${builtins.toJSON (lib.mapAttrs (_: v: v.listenAddresses) caddy.virtualHosts)}"
        ++ lib.optional (
          forgejo.services.tailscale.permitCertUid != caddy.user
        ) "tailscaled lets ${builtins.toJSON forgejo.services.tailscale.permitCertUid} fetch certificates, not Caddy"
        ++ lib.optional (forgejo.services.tailscale.serve.enable) "tailscale serve is managed"
        ++ lib.optional (
          lib.elem 443 forgejo.networking.firewall.allowedTCPPorts
          || forgejo.networking.firewall.interfaces != { }
        ) "443 is open beyond the agents slice"
        ++ lib.optional (
          !lib.elem "iptables -A nixos-fw -p tcp -s 10.142.16.0/24 -d 192.168.2.3 --dport 443 -j nixos-fw-accept" (
            lib.splitString "\n" forgejo.networking.firewall.extraCommands
          )
        ) "the firewall does not let the agents slice to 192.168.2.3:443";
    in
    {
      ciMatrixSystems = [ "test-forgejo-lan-https" ];

      # Forgejo's HTTPS on its home LAN address, for swan-lake's agents
      # slice: Caddy's adapted configuration listens on 192.168.2.3:443
      # alone, takes the certificate from tailscaled, which lets Caddy
      # fetch it, and proxies to Forgejo's HTTP; the firewall opens 443 to
      # the slice alone; tailscale serve is left as it is.
      tests.forgejo-lan-https =
        assert lib.assertMsg (failures == [ ]) "forgejo-lan-https: ${lib.concatStringsSep "; " failures}";
        pkgs.runCommand "forgejo-lan-https"
          {
            nativeBuildInputs = [
              caddy.package
              pkgs.jq
            ];
          }
          ''
            HOME=$TMPDIR caddy adapt --config ${caddy.configFile} --adapter caddyfile >caddy.json
            jq -e '
              [.apps.http.servers[].listen[]] == ["192.168.2.3:443"]
              and ([.apps.http.servers[].automatic_https.disable_redirects] | all)
              and .apps.tls.automation.policies
                == [{subjects: ["forgejo.lynx-lizard.ts.net"], get_certificate: [{via: "tailscale"}]}]
              and ([.. | objects | select(.handler? == "reverse_proxy") | .upstreams[].dial]
                == ["127.0.0.1:3000"])
            ' caddy.json || {
              cat caddy.json >&2
              echo "forgejo-lan-https: Caddy's configuration is not the expected one" >&2
              exit 1
            }
            touch $out
          '';
    };

  flake.nixosConfigurations.forgejo = lib.mkForce (
    self.clan.nixosConfigurations.forgejo.extendModules {
      specialArgs.inventoryHostName = "forgejo";
    }
  );

  flake.nixosModules.forgejo-configuration =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      lanAddress = config.inventory.hostIpAllocation.home.primary.address;
      # swan-lake's agents slice of its servers VLAN.
      agentsSlice = "10.142.16.0/24";
      # swan-lake's Nix builder nix-builder-valak (its
      # inventory/networks/servers.toml).
      nixBuilderValak = "10.142.1.110";
      commonPackages = inputs.common.packages.${pkgs.stdenv.hostPlatform.system};
    in
    {
      key = "nixos-config.modules.nixos.forgejo-configuration";
      imports = [
        self.nixosModules.baseline
        self.nixosModules.lxc
      ];

      config = {
        networking.hostName = "forgejo";

        environment.systemPackages =
          let
            cfg = config.services.forgejo;
            forgejo-cli = pkgs.writeScriptBin "forgejo-cli" ''
              #!${pkgs.runtimeShell}
              sudo=exec
              if [[ "$USER" != ${cfg.user} ]]; then
                sudo='exec /run/wrappers/bin/sudo -u ${cfg.user} -g ${cfg.group} --preserve-env=FORGEJO_WORK_DIR --preserve-env=FORGEJO_CUSTOM'
              fi
              export FORGEJO_WORK_DIR=${cfg.stateDir}
              export FORGEJO_CUSTOM=${cfg.customDir}
              $sudo ${pkgs.runtimeShell} -c 'cd ${cfg.stateDir} && exec ${lib.getExe cfg.package} "$@"' forgejo-cli "$@"
            '';
          in
          [
            forgejo-cli
            pkgs.emacs-nox
            pkgs.git-crypt
          ];

        nix.gc = {
          automatic = true;
          dates = "weekly";
          options = "--delete-older-than 30d";
        };

        sops.secrets.smtp2go-username = { };
        sops.secrets.smtp2go-password = { };
        sops.secrets."garage/key-id" = { };
        sops.secrets."garage/secret-key" = { };

        users.users.git = {
          home = config.services.forgejo.stateDir;
          group = "forgejo";
          useDefaultShell = true;
          isSystemUser = true;
        };

        services.forgejo = {
          enable = true;
          package = pkgs.forgejo; # at least 9.0, for SSH keys in push mirror
          user = "git";

          settings = {
            service = {
              DISABLE_REGISTRATION = true;
            };
            repository = {
              DEFAULT_BRANCH = "master";
              DEFAULT_PRIVATE = "private";
            };
            server = {
              HTTP_ADDR = "127.0.0.1";
              DOMAIN = "forgejo.lynx-lizard.ts.net";
              ROOT_URL = "https://forgejo.lynx-lizard.ts.net/";
              SSH_TRUSTED_USER_CA_KEYS = lib.concatStringsSep "," config.swanLake.sshTrust.userCaKeyLines;
              SSH_AUTHORIZED_PRINCIPALS_ALLOW = "username";
              SSH_CREATE_AUTHORIZED_PRINCIPALS_FILE = true;
            };
            mailer = {
              ENABLED = true;
              PROTOCOL = "smtps";
              SMTP_ADDR = "mail.smtp2go.com";
              SMTP_PORT = 465;
              FROM = "host-forgejo@binarin.info";
            };
            # Regenerate authorized_keys & authorized_principals on startup
            # because the forgejo binary path (in nix store) is embedded in
            # both files and changes on every package update.
            "cron.resync_all_sshkeys" = {
              ENABLED = true;
              RUN_AT_START = true;
              SCHEDULE = "@every 24h";
            };
            "cron.resync_all_sshprincipals" = {
              ENABLED = true;
              RUN_AT_START = true;
              SCHEDULE = "@every 24h";
            };

            # Merge drivers for bumps on both sides: of our own inputs in a
            # flake.lock (declared at master or experiment/*, see lock-entry's
            # README in common), and of swl's version. The attributes are
            # global because Forgejo checks for conflicts in a bare repository,
            # where git does not read .gitattributes. Driver names have to be
            # in lower case, as Forgejo lowercases these keys.
            "git.config" = {
              "core.attributesFile" = "${pkgs.writeText "forgejo-gitattributes" ''
                flake.lock merge=flakelock
                tools/swl/version.nix merge=swl-version
              ''}";
              "merge.flakelock.driver" = lib.concatStringsSep " " [
                (lib.getExe commonPackages.lock-entry)
                "merge --repositories ${config.services.forgejo.repositoryRoot}"
                "--ours common=binarin/swan-lake-common"
                "--ours common-next=binarin/swan-lake-common"
                "--ours zwanenzang=binarin/zwanenzang"
                "%O %A %B"
              ];
              "merge.swl-version.driver" = "${lib.getExe commonPackages.swl} merge-driver version %O %A %B";
            };

            time = {
              DEFAULT_UI_LOCATION = "Europe/Amsterdam";
            };
            storage = {
              STORAGE_TYPE = "minio";
              MINIO_USE_SSL = true;
              MINIO_ENDPOINT = "s3.lynx-lizard.ts.net";
              MINIO_BUCKET = "forgejo-artifacts";
              MINIO_LOCATION = "garage";
            };
            attachment.MINIO_BASE_PATH = "attachments/";
            lfs.MINIO_BASE_PATH = "lfs/";
            avatar.MINIO_BASE_PATH = "avatars/users/";
            repo-avatar.MINIO_BASE_PATH = "avatars/repositories/";
            repo-archive.MINIO_BASE_PATH = "archives/";
            packages.MINIO_BASE_PATH = "packages/";
            "storage.actions_log".MINIO_BASE_PATH = "actions/logs/";
            "actions.artifacts".MINIO_BASE_PATH = "actions/artifacts/";
          };
          secrets = {
            storage = {
              MINIO_ACCESS_KEY_ID = "${config.sops.secrets."garage/key-id".path}";
              MINIO_SECRET_ACCESS_KEY = "${config.sops.secrets."garage/secret-key".path}";
            };
            mailer = {
              USER = "${config.sops.secrets.smtp2go-username.path}";
              PASSWD = "${config.sops.secrets.smtp2go-password.path}";
            };
          };
        };

        # The web UI and the API on the home LAN address too, for swan-lake's
        # agent host focalor (its machines/focalor.nix, ADR-0016), which maps
        # ROOT_URL's name to this address: Caddy listens there alone, with
        # that name's certificate from the local tailscaled, and proxies to
        # Forgejo's HTTP. The firewall lets only swan-lake's agents slice
        # and its builder nix-builder-valak reach it; the router lets only
        # the agent hosts and the builder through. The SaaS tailnet's
        # `tailscale serve` stays as it is.
        services.caddy = {
          enable = true;
          # No HTTP listener for redirects: only the address's 443.
          globalConfig = ''
            auto_https disable_redirects
          '';
          virtualHosts.${config.services.forgejo.settings.server.DOMAIN} = {
            listenAddresses = [ lanAddress ];
            extraConfig = ''
              tls {
                get_certificate tailscale
              }
              reverse_proxy http://${config.services.forgejo.settings.server.HTTP_ADDR}:${toString config.services.forgejo.settings.server.HTTP_PORT}
            '';
          };
        };
        services.tailscale.permitCertUid = config.services.caddy.user;
        networking.firewall.extraCommands = ''
          iptables -A nixos-fw -p tcp -s ${agentsSlice} -d ${lanAddress} --dport 443 -j nixos-fw-accept
          iptables -A nixos-fw -p tcp -s ${nixBuilderValak} -d ${lanAddress} --dport 443 -j nixos-fw-accept
        '';

        services.openssh.extraConfig = ''
          Match User git
          AuthorizedPrincipalsFile %h/.ssh/authorized_principals
          AuthorizedKeysFile %h/.ssh/authorized_keys
        '';

        system.stateVersion = "24.05";
        swanLake.exportMetrics.enable = true;
      };
    };
}
