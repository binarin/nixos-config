{ self, inputs, ... }:
{
  flake.nixosModules.binarin-workstation =
    { lib, ... }:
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

      # Two definitions rather than a wrapper importing common's module, so both
      # stay at the same import depth and the merged lists keep their order.
      home-manager.users.binarin = lib.mkMerge [
        inputs.common.homeModules.binarin-workstation
        self.homeModules.binarin-workstation
      ];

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

      # The git identity, persisted state and the alt-1 ssh agent are in
      # common's binarin-workstation, which the NixOS module above defines
      # beside this one.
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
        inputs.common.homeModules.desktop-essentials
      ]
      ++ (lib.optionals osConfig.services.graphical-desktop.enable [
        self.homeModules.niri-local
        inputs.common.homeModules.niri
        # self.homeModules.hyprland
        inputs.common.homeModules.wezterm
        inputs.common.homeModules.foot
        inputs.common.homeModules.fonts
        inputs.common.homeModules.syncthing
        self.homeModules.syncthing-local
        self.homeModules.smart-browser-chooser
        inputs.common.homeModules.firefox
      ]);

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

      # Desktop entries that open terminals on this repo's hosts.
      xdg.dataFile = lib.mkIf osConfig.services.graphical-desktop.enable (
        with lib;
        (pipe "${self}/files/xdg-applications" [
          builtins.readDir
          (filterAttrs (n: v: v == "regular" && hasSuffix ".desktop" n))
          attrNames
          (flip genAttrs' (
            fn: nameValuePair "applications/${fn}" { source = self.lib.self.file "xdg-applications/${fn}"; }
          ))
        ])
      );

      # Work hosts get the work agent (alt-1) only, never the default agent
      # with the personal certificates. Elsewhere (no alt-1 there) *.k.b
      # keeps forwarding whatever agent was forwarded in.
      programs.ssh.settings."Match originalhost *.k.b".IdentityAgent =
        "~/.ssh/ssh-agent-alt-1.socket";
    };
}
