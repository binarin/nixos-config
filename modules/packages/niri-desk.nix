{ self, ... }:
let
  selfLib = self.lib.self;
  packageFn =
    { rustPlatform }:
    rustPlatform.buildRustPackage {
      pname = "niri-desk";
      version = "0.1.0";
      src = selfLib.dir' "packages/niri-desk";
      cargoLock.lockFile = selfLib.file' "packages/niri-desk/Cargo.lock";
      meta.mainProgram = "niri-desk";
    };
in
{
  perSystem =
    { pkgs, ... }:
    {
      packages.niri-desk = pkgs.callPackage packageFn { };
    };

  flake.overlays.niri-desk = final: prev: {
    niri-desk = final.callPackage packageFn { };
  };

  # The niri-desk daemon routes the workspace keys (Mod+1..0 in config.kdl),
  # pins screens out of that routing (Mod+Shift+0, shown in waybar), places
  # workspaces when kanshi switches desks, and writes the layout switch
  # binding (Ctrl+Backslash) to dynamic-binds.kdl outside Emacs.
  flake.homeModules.niri-desk =
    {
      self',
      config,
      lib,
      ...
    }:
    let
      cfg = config.services.niri-desk;
    in
    {
      key = "nixos-config.modules.home.niri-desk";
      options.services.niri-desk = with lib; {
        enable = mkOption {
          type = types.bool;
          default = true;
        };
        package = mkOption {
          type = types.package;
          default = self'.packages.niri-desk;
        };
        kanshiPackage = mkOption {
          type = types.package;
          default = config.services.kanshi.package;
          description = "kanshi whose kanshictl re-applies the desk after a niri config reload.";
        };
        dynamicBindsFile = mkOption {
          type = types.str;
          default = "${config.xdg.configHome}/niri/dynamic-binds.kdl";
          description = "niri config file, included by config.kdl, that the daemon writes the layout switch binding to.";
        };
        systemdTarget = mkOption {
          type = types.str;
          default = config.wayland.systemd.target;
        };
        logLevel = mkOption {
          type = types.enum [
            "warn"
            "error"
            "info"
            "debug"
            "trace"
          ];
          default = "info";
        };
      };
      config = lib.mkIf cfg.enable {
        # niri binds and kanshi profiles call it.
        home.packages = [ cfg.package ];

        # A pin on the bar of each pinned output.
        programs.waybar.settings.mainBar = {
          modules-right = lib.mkBefore [ "custom/niri-desk-pin" ];
          "custom/niri-desk-pin" = {
            return-type = "json";
            exec = "${lib.getExe cfg.package} pinned --waybar";
          };
        };

        systemd.user.services.niri-desk = {
          Install.WantedBy = [ cfg.systemdTarget ];
          Unit = {
            Description = "Route niri workspace keys, place workspaces per desk and bind the layout switch key";
            ConditionEnvironment = "NIRI_SOCKET";
            After = [ cfg.systemdTarget ];
            BindsTo = [ cfg.systemdTarget ];
          };
          Service = {
            Type = "simple";
            Restart = "always";
            Environment = [ "RUST_LOG=${cfg.logLevel}" ];
            ExecStart = lib.escapeShellArgs [
              (lib.getExe cfg.package)
              "daemon"
              "--kanshictl"
              (lib.getExe' cfg.kanshiPackage "kanshictl")
              "--dynamic-binds-file"
              cfg.dynamicBindsFile
            ];
          };
        };
      };
    };
}
