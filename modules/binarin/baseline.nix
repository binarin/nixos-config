{
  self,
  inputs,
  config,
  lib,
  ...
}:
let
  flakeConfig = config;
  selfLib = self.lib.self;
in
{
  flake.nixosModules.binarin-baseline =
    { config, lib, ... }:
    {
      key = "nixos-config.modules.nixos.binarin-baseline";

      imports = [
        self.nixosModules.home-manager
        self.nixosModules.impermanence
        self.nixosModules.sops
        self.nixosModules.nix
        inputs.common.modules.nixos.ssh-trust
      ];

      # Define sops secret for user-binarin-age
      # This gets decrypted using SSH host key (configured by sops module)
      # and made available to home-manager sops module
      sops.secrets.user-binarin-age =
        lib.mkIf (builtins.pathExists "${self}/secrets/${config.networking.hostName}/user-binarin-age")
          {
            sopsFile = selfLib.file' "secrets/${config.networking.hostName}/user-binarin-age";
            format = "binary";
            owner = "binarin";
            group = "binarin";
            mode = "0400";
          };

      programs.zsh.enable = true;

      users.users = {
        binarin = {
          # Only makes sense for hosts used over SSH, as the
          # connection is intermittent, but everything can keep
          # functioning. But services lifetime can be frequently tied
          # to wayland session lifetime (i.e. emacs daemon), and then
          # `linger` can produce strange combinations of running
          # services - so for graphical desktop the graphical user
          # session is a more natural.
          linger = !config.services.graphical-desktop.enable;

          description = "Alexey Lebedeff";
          uid = 1000;
          isNormalUser = true;
          home = "/home/binarin";
          createHome = true;
          group = "binarin";
          shell = "/run/current-system/sw/bin/zsh";
          extraGroups = [
            "users"
            "wheel"
            "pcap"
            "nix-access-tokens"
          ];
        };
      };

      swanLake.sshTrust.accounts.binarin.extraPrincipals = [
        "root"
        "binarin"
      ];

      users.groups = {
        binarin = {
          gid = 1000;
        };
      };

      nix.settings.trusted-users = [ "binarin" ];

      home-manager.users.binarin =
        { osConfig, lib, ... }:
        {
          imports = [
            inputs.common.homeModules.binarin-baseline
            self.homeModules.impermanence
          ];
          config = {
            home.homeDirectory = "/home/binarin";
            home.username = "binarin";
            home.stateVersion = lib.mkDefault osConfig.system.stateVersion;
          };
        };

    };
}
