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

  # The niri-desk daemon routes the workspace keys (Mod+1..0 in config.kdl)
  # to the slots PROJECT/n of the current project, switches projects
  # (Mod+F1..F12, the current one shown in waybar), pins screens out of that
  # routing (Mod+Shift+0, shown in waybar), places workspaces when kanshi
  # switches desks, and writes the layout switch binding (Ctrl+Backslash) to
  # dynamic-binds.kdl outside Emacs.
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
        projects = mkOption {
          type = types.listOf (types.strMatching "[^/[:space:]]+");
          default = [
            "home"
            "swan-lake"
            "booking"
            "forcode"
            "zwaansnavel"
          ]
          ++ genList (i: "proj-${toString (i + 6)}") 7;
          description = "Projects by function key: the first is on Mod+F1 and must be home, the twelfth on Mod+F12.";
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
        assertions = [
          {
            assertion = cfg.projects != [ ] && lib.head cfg.projects == "home" && lib.length cfg.projects <= 12;
            message = "services.niri-desk.projects: home first (Mod+F1), at most 12 projects (F1..F12).";
          }
          {
            assertion = lib.allUnique cfg.projects;
            message = "services.niri-desk.projects: each project once.";
          }
        ];

        # niri binds and kanshi profiles call it.
        home.packages = [ cfg.package ];

        programs.waybar.settings.mainBar = {
          # The current project, on every bar.
          modules-left = lib.mkBefore [ "custom/niri-desk-project" ];
          "custom/niri-desk-project" = {
            return-type = "json";
            exec = "${lib.getExe cfg.package} project --waybar";
          };
          # A pin on the bar of each pinned output.
          modules-right = lib.mkBefore [ "custom/niri-desk-pin" ];
          "custom/niri-desk-pin" = {
            return-type = "json";
            exec = "${lib.getExe cfg.package} pinned --waybar";
          };
        };

        systemd.user.services.niri-desk = {
          Install.WantedBy = [ cfg.systemdTarget ];
          Unit = {
            Description = "Route niri workspace keys per project, place workspaces per desk and bind the layout switch key";
            ConditionEnvironment = "NIRI_SOCKET";
            After = [ cfg.systemdTarget ];
            BindsTo = [ cfg.systemdTarget ];
          };
          Service = {
            Type = "simple";
            Restart = "always";
            Environment = [ "RUST_LOG=${cfg.logLevel}" ];
            ExecStart = lib.escapeShellArgs (
              [
                (lib.getExe cfg.package)
                "daemon"
                "--kanshictl"
                (lib.getExe' cfg.kanshiPackage "kanshictl")
                "--dynamic-binds-file"
                cfg.dynamicBindsFile
              ]
              ++ lib.concatMap (project: [
                "--project"
                project
              ]) cfg.projects
            );
          };
        };
      };
    };
}
