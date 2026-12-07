{ self, inputs, ... }:
{
  flake.nixosModules.binarin-workstation =
    { ... }:
    {
      key = "nixos-config.modules.nixos.binarin-workstation";

      imports = [
        self.nixosModules.binarin-baseline
        self.nixosModules.home-manager
        self.nixosModules.impermanence
        inputs.common.nixosModules.stylix
        self.nixosModules.gnupg
        self.nixosModules.emacs
        inputs.common.nixosModules.binarin-nix-dev
        inputs.common.nixosModules.age-encryption
        inputs.common.nixosModules.ai-tools
        inputs.common.nixosModules.devenv
      ];

      users.users.binarin.extraGroups = [
        "dialout"
        "docker"
        "i2c"
        "libvirtd"
        "lxd"
        "networkmanager"
        "plugdev" # QMK
        "transmission"
        "tss" # for TPM2
        "users"
        "vboxusers"
        "video"
        "wheel"
        "wireshark"
      ];

      hardware.keyboard.qmk.enable = true;

      home-manager.users.binarin = self.homeModules.binarin-workstation;

      # nixpkgs.config.permittedInsecurePackages = [
      #   "qtwebengine-5.15.19"
      # ];

      # nixpkgs.overlays = [
      #   self.overlays.my-google-chrome
      # ];
    };

  flake.homeModules.binarin-workstation =
    {
      lib,
      osConfig,
      pkgs,
      inputs',
      ...
    }:
    {
      key = "nixos-config.modules.home.binarin-workstation";

      imports = [
        self.homeModules.impermanence
        self.homeModules.git
        self.homeModules.emacs
        inputs.common.homeModules.ai-tools
        self.homeModules.pi-agent-config
        inputs.common.homeModules.direnv
        inputs.common.homeModules.interactive-cli
        self.homeModules.interactive-cli-local
        self.homeModules.sops
        self.homeModules.gnupg
        inputs.common.homeModules.binarin-nix-dev
        inputs.common.homeModules.age-encryption
        self.homeModules.desktop-essentials
      ]
      ++ (lib.optionals osConfig.services.graphical-desktop.enable [
        self.homeModules.niri
        # self.homeModules.hyprland
        self.homeModules.wezterm
        self.homeModules.foot
        self.homeModules.fonts
        inputs.common.homeModules.syncthing
        self.homeModules.syncthing-local
        self.homeModules.firefox
      ]);

      programs.git = {
        settings.user = {
          name = "Alexey Lebedeff";
          email = "binarin@binarin.info";
        };
      };

      home.packages = with pkgs; [
        ksso
        klaude
        (pkgs.callPackage "${self}/packages/aws-workspaces/package.nix" { })
        # aws-workspaces
        swi-prolog
        scryer-prolog
        gopass
        dos2unix
        bleeding.forgejo-cli
        inputs'.niks3.packages.niks3
      ];

      impermanence.local-files = [
      ];

      impermanence.local-directories = [
        ".cache/nix"
        ".local/state/home-manager"
        ".local/state/nix"
        ".local/share/forgejo-cli"
      ];

      impermanence.persist-files = [
        {
          file = ".git-credentials";
          method = "symlink";
        }
      ];

      impermanence.persist-directories = [
        "personal-workspace"
        "org"
        "annex"
        "finance"
        ".ssh"
        ".local/share/gopass"
        ".config/gopass"
        ".config/qmk"
        ".config/swl"
      ];

      systemd.user.services.ssh-agent-alt-1 = {
        Install.WantedBy = [ "default.target" ];
        Unit = {
          Description = "SSH authentication agent - alternative no. 1";
          Documentation = "man:ssh-agent(1)";
        };
        Service = {
          ExecStart = "${lib.getExe' pkgs.openssh "ssh-agent"} -D -a %h/.ssh/ssh-agent-alt-1.socket";
          SuccessExitStatus = 2;
        };
      };

      # Holds only the murmur login certificate (swan-lake's `ssh-ca-profile
      # murmur`); used to log in to murmur and never forwarded.
      systemd.user.services.ssh-agent-murmur = {
        Install.WantedBy = [ "default.target" ];
        Unit = {
          Description = "SSH authentication agent - murmur login";
          Documentation = "man:ssh-agent(1)";
        };
        Service = {
          ExecStart = "${lib.getExe' pkgs.openssh "ssh-agent"} -D -a %h/.ssh/ssh-agent-murmur.socket";
          SuccessExitStatus = 2;
        };
      };

      # Work hosts get the work agent (alt-1) only, never the default agent
      # with the personal certificates. Elsewhere (no alt-1 there) *.k.b
      # keeps forwarding whatever agent was forwarded in.
      programs.ssh.settings."Match originalhost *.k.b".IdentityAgent =
        "~/.ssh/ssh-agent-alt-1.socket";
    };
}
