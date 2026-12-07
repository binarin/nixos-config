{
  self,
  inputs,
  ...
}:
{
  flake.systemModules.bubuntu =
    { lib, pkgs, nixosModulesPath, ... }:
    {
      key = "nixos-config.systemModules.bubuntu";

      disabledModules = [
        "${inputs.system-manager}/nix/modules/upstream/nixpkgs"
        "${inputs.system-manager}/nix/modules/upstream/nixpkgs/nginx.nix"
        (nixosModulesPath + "/services/web-servers/nginx/")
      ];

      imports =
        [
          self.systemModules.sysctl
          self.systemModules.nix-path
          self.systemModules.logind
          self.systemModules.uwsm
          self.systemModules.apt-packages
          self.systemModules.chrome-policies
          self.systemModules.compat
          inputs.common.modules.generic.chrome-policies

          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/firewall.nix"
          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/nix.nix"
          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/programs/ssh.nix"
          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/security-wrappers.nix"
          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/security/sudo.nix"
          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/userborn.nix"
          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/users-groups.nix"
          "${inputs.system-manager}/nix/modules/upstream/nixpkgs/openssh.nix"
        ]
        ++ map (path: nixosModulesPath + path) [
          "/misc/meta.nix"
          "/misc/ids.nix"
          "/security/acme/"
          "/security/sudo.nix"
          "/security/wrappers/"
          "/config/nix.nix"
          "/config/nix-channel.nix"
          "/config/nix-flakes.nix"
          "/config/nix-remote-build.nix"
          "/misc/nixpkgs-flake.nix"
          "/services/system/userborn.nix"
          "/system/build.nix"
        ];

      options = {
        lib = lib.mkOption {
          type = lib.types.attrsOf lib.types.raw;
          default = { };
          internal = true;
        };

        system.activationScripts.users = lib.mkOption {
          type = lib.types.str;
          default = "";
        };

        system.userActivationScripts = lib.mkOption {
          type = lib.types.attrsOf lib.types.unspecified;
          default = { };
        };

        fonts.fontconfig.enable = lib.mkOption {
          type = lib.types.bool;
          default = false;
        };

        # The stubs below follow system-manager's upstream/nixpkgs/default.nix,
        # which is disabled above.

        # nix-channel.nix registers pre-switch checks, which system-manager
        # does not run.
        system.preSwitchChecks = lib.mkOption {
          type = lib.types.attrsOf lib.types.raw;
          default = { };
        };

        nix.channel.enable = lib.mkOption {
          internal = true;
        };

        # The activation scripts that sops-nix's module sets. Secrets come from
        # systemModules.sops instead, so system-manager's sops-nix.nix, which
        # switches sops-nix to systemd activation, is not imported.
        system.activationScripts.generate-age-key = lib.mkOption {
          type = lib.types.raw;
          default = "";
        };
        system.activationScripts.setupSecrets = lib.mkOption {
          type = lib.types.raw;
          default = "";
        };
        system.activationScripts.setupSecretsForUsers = lib.mkOption {
          type = lib.types.raw;
          default = "";
        };

        # Set by config/nix.nix; there is no display manager module here.
        services.displayManager.hiddenUsers = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          default = [ ];
        };

        i18n.glibcLocales = lib.mkOption {
          type = lib.types.package;
          default = pkgs.glibcLocales;
          defaultText = lib.literalExpression "pkgs.glibcLocales";
        };
      };

      config = {
        environment.systemPackages = [
          pkgs.system-manager
        ];

        boot.kernel.sysctl = {
          "kernel.unprivileged_userns_clone" = lib.mkDefault 1;
          "kernel.apparmor_restrict_unprivileged_userns" = lib.mkDefault 0;
        };

        services.logind.lidSwitchExternalPower = lib.mkDefault "ignore";
        services.logind.lidSwitchDocked = lib.mkDefault "ignore";
      };
    };
}
