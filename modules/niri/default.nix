{
  self,
  inputs,
  lib,
  ...
}:
let
  selfLib = self.lib.self;
  niriCargo = builtins.fromTOML (selfLib.read' "packages/niri-dynamic-keybindings/Cargo.toml");
in
{
  flake.overlays.niri =
    final: prev:
    lib.optionalAttrs (prev ? bleeding) {
      # from unstable to get 26.04
      niri = final.bleeding.niri.overrideAttrs (prevAttrs: {
        patches = prevAttrs.patches ++ [
          # my experimental patch for tile coords exposure
          (final.fetchpatch {
            url = "https://github.com/binarin/niri/commit/8845282c78d1c2742c0adf53bdfadbf5d87e503d.patch";
            hash = "sha256-qQ8CPDIHUzX5cGAsdTiyC3vSjyfyDYjOROQ0K9NgZRg=";
          })
          # https://github.com/niri-wm/niri/pull/3910
          (final.fetchpatch {
            url = "https://github.com/niri-wm/niri/commit/164c9575cdb37ee8e57951eea7dac3ce957579c2.patch";
            hash = "sha256-at6S/DeGwdhsJ+zicSFezE71/KbiNo8FMTsZ6hVYN9c=";
          })
        ];
      });
    };

  flake.nixosModules.niri =
    {
      pkgs,
      lib,
      config,
      ...
    }:
    let
      # wrapper script for `binPath` since the option type is `path`
      niriSession = lib.getExe (
        pkgs.writeShellScriptBin "niriSession" ''
          ${lib.getExe config.programs.niri.package} --session
        ''
      );
    in
    {
      key = "nixos-config.modules.nixos.niri";

      imports = [
        self.nixosModules.gui
        self.nixosModules.wayland
        self.nixosModules.swayidle
      ];

      programs.niri.enable = true;

      # Route the file chooser to the gtk portal (classic GtkFileChooser with
      # XDG dirs + bookmarks) instead of gnome's Nautilus/GTK4 picker. The niri
      # module keys FileChooser routing off useNautilus; ScreenCast stays on
      # gnome (required for niri screencast) regardless.
      programs.niri.useNautilus = false;

      environment.systemPackages = with pkgs; [
        # Things used by the default config
        alacritty
        fuzzel

        # automatically started if installed
        xwayland-satellite
      ];

      services.gnome.gcr-ssh-agent.enable = false;

      programs.uwsm = {
        enable = true;
        waylandCompositors = {
          niri = {
            prettyName = "niri";
            comment = "niri compositor managed by UWSM";
            binPath = niriSession;
          };
        };
      };
    };

  flake.homeModules.niri =
    {
      config,
      pkgs,
      lib,
      ...
    }:
    {
      key = "nixos-config.modules.home.niri";

      imports = [
        self.homeModules.wayland
        self.homeModules.fuzzel
        self.homeModules.waybar
        self.homeModules.swaync
        self.homeModules.wl-kbptr
        self.homeModules.swayidle
        self.homeModules.niri-dynamic-keybindings
        self.homeModules.niri-desk
        self.homeModules.wprintidle
        self.homeModules.herdr-slice
      ];

      config = {
        programs.herdr-slice.enable = lib.mkDefault true;

        home.packages = [
          self.packages."${pkgs.stdenv.hostPlatform.system}".sshmenu
        ];

        home.localCheckoutLinks.files =
          lib.genAttrs'
            [
              "config.kdl"
              "dynamic-outputs.kdl"
            ]
            (
              niri_cfg:
              lib.nameValuePair
                "${lib.removePrefix "${config.home.homeDirectory}/" config.xdg.configHome}/niri/${niri_cfg}"
                {
                  checkout = "nixos-config";
                  source = "modules/niri/${niri_cfg}";
                  fallback = selfLib.file' "modules/niri/${niri_cfg}";
                }
            );

        home.activation.niri-config-materialize = lib.hm.dag.entryAfter [ "reconcileLocalCheckoutLinks" ] ''
          run touch ${config.xdg.configHome}/niri/dynamic-binds.kdl
        '';

        # KDE's kbuildsycoca needs an applications.menu to index .desktop files.
        # Since we run niri (not Plasma), there's no default menu file.
        # XDG_MENU_PREFIX is set to "nirisession-" by the session, so we provide
        # a minimal menu that includes all .desktop files from XDG_DATA_DIRS.
        xdg.configFile."menus/nirisession-applications.menu".text = ''
          <!DOCTYPE Menu PUBLIC "-//freedesktop//DTD Menu 1.0//EN"
           "http://www.freedesktop.org/standards/menu-spec/1.0/menu.dtd">
          <Menu>
            <Name>Applications</Name>
            <DefaultAppDirs/>
            <DefaultDirectoryDirs/>
            <Include><All/></Include>
            <DefaultLayout>
              <Merge type="menus"/>
              <Merge type="files"/>
            </DefaultLayout>
            <DefaultMergeDirs/>
          </Menu>
        '';

        xdg.portal.extraPortals = [
          pkgs.kdePackages.kwallet
          pkgs.kdePackages.xdg-desktop-portal-kde
          pkgs.kdePackages.polkit-kde-agent-1
        ];
      };
    };
}
