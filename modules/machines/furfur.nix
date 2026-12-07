{
  self,
  inputs,
  lib,
  config,
  ...
}:
let
  selfLib = self.lib.self;
  flakeConfig = config;
in
{
  clan.machines.furfur = {
    imports = [
      self.nixosModules.furfur-configuration
      {
        networking.hostName = "furfur";
      }
    ];
    nixpkgs.pkgs = self.lib.nixpkgs;
  };

  flake.nixosModules.furfur-configuration =
    {
      pkgs,
      config,
      lib,
      ...
    }:
    {
      key = "nixos-config.modules.nixos.furfur-configuration";

      imports = [
        self.nixosModules.baseline
        inputs.common.nixosModules.srvos-bits

        self.nixosModules.impermanence
        inputs.disko.nixosModules.disko

        inputs.common.nixosModules.systemd-boot
        self.nixosModules.tailscale
        inputs.common.nixosModules.wireguard-trappist
        inputs.common.nixosModules.impure-nix-setup

        inputs.common.nixosModules.microsoft-surface

        inputs.common.nixosModules.kanata
        inputs.common.nixosModules.niri
        self.nixosModules.firefox
        inputs.common.nixosModules.bluetooth
        self.nixosModules.binarin-workstation
        inputs.common.nixosModules.binarin-podman
        inputs.common.nixosModules.binarin-nix-dev
      ];

      swanLake.personalNixCache.useHomeNet = false;
      users.users.binarin.extraGroups = [ "i2c" ];
      hardware.i2c.enable = true;

      services.meshcentral.enable = true;
      services.avahi.enable = true;
      swanLake.wireguardTrappist.enable = true;
      swanLake.exportMetrics.enable = true;
      home-manager.users.binarin = self.homeModules.furfur-binarin;

      nixos-config.nix.accessTokens = {
        "github.com" = "extra-access-tokens/github.com";
      };
      system.stateVersion = "25.11";
      networking.hostName = "furfur";
      impermanence.enable = true;

      # services.kanata.keyboards.all.devices = [
      #   "/dev/input/by-path/platform-MSHW0263:00-event-kbd"
      # ];

      # Disable autostart for kanata - start manually with `systemctl start kanata-all`
      systemd.services.kanata-all.wantedBy = lib.mkForce [ ];

      services.logind.settings.Login = {
        HandlePowerKey = "suspend";
        HandlePowerKeyLongPress = "poweroff";

        HandleLidSwitch = "suspend";
        HandleLidSwitchExternalPower = "ignore";
        HandleLidSwitchDocked = "ignore";

        IdleAction = "ignore";
        IdleActionSec = "150";
      };

      boot.kernelParams = [
        "i915.enable_psr=0"
      ];

      boot.blacklistedKernelModules = [
        "intel_ipu6"
        "intel_ipu6_isys"
      ];

      fileSystems."/persist".neededForBoot = true;
      fileSystems."/local".neededForBoot = true;

      boot.initrd.luks.devices.luks1.crypttabExtraOpts = [
        "fido2-device=auto"
        "token-timeout=10s"
      ];

      systemd.tmpfiles.settings."10-persistent-ownership" = {
        "/persist/home/binarin".d = {
          user = "binarin";
          group = "binarin";
          mode = "0700";
        };
        "/local/home/binarin".d = {
          user = "binarin";
          group = "binarin";
          mode = "0700";
        };
        "/nix/var/nix/profiles/per-user/binarin".d = {
          user = "binarin";
          group = "binarin";
          mode = "0755";
        };
      };

      sops.secrets.agares_password = { };

      sops.secrets.ssh-local-common = {
        sopsFile = selfLib.file' "secrets/ssh-local-config.yaml";
        key = "common";
        owner = "binarin";
        mode = "0400";
      };

      sops.secrets.ssh-local-offsite = {
        sopsFile = selfLib.file' "secrets/ssh-local-config.yaml";
        key = "offsite";
        owner = "binarin";
        mode = "0400";
      };

      sops.templates.networkmanager-env-file.content = ''
        AGARES_PSK=${config.sops.placeholder.agares_password}
      '';

      time.hardwareClockInLocalTime = true;

      # zram pages are not charged to the cgroup that swapped them out, so their
      # compressed size comes on top of app.slice's 80% cap. Half of RAM is the
      # uncompressed size: at the roughly 4:1 that zstd gets on this desktop's
      # anonymous memory, a full device takes about an eighth of RAM.
      zramSwap = {
        enable = true;
        algorithm = "zstd";
        memoryPercent = 50;
      };
      boot.kernel.sysctl."vm.swappiness" = 180;

      # Builds run in nix-daemon.service, outside the user session's slices and
      # their caps. Heavier builds belong on the CI machines. Builds inherit the
      # daemon's OOM score: when the whole host runs out, the kernel kills the
      # largest build before anything in the session.
      systemd.services.nix-daemon.serviceConfig = {
        MemoryHigh = "12G";
        MemoryMax = "16G";
        OOMScoreAdjust = lib.mkForce 1000;
      };

      services.displayManager = {
        defaultSession = lib.mkForce "niri-uwsm";
      };

      networking.networkmanager.enable = true;
      networking.networkmanager.ensureProfiles = {
        environmentFiles = [
          config.sops.templates.networkmanager-env-file.path
        ];

        profiles = {
          agares = {
            connection = {
              id = "agares";
              type = "wifi";
            };
            ipv4 = {
              method = "auto";
            };
            ipv6 = {
              addr-gen-mode = "stable-privacy";
              method = "auto";
            };
            wifi = {
              mode = "infrastructure";
              ssid = "agares";
            };
            wifi-security = {
              key-mgmt = "wpa-psk";
              psk = "$AGARES_PSK";
            };
          };
        };
      };
    };

  flake.homeModules.furfur-binarin =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      laptop = "LG Display 0x06B1 0x002127A1";
      dell = "Dell Inc. DELL U4025QW J7Q6FP3";
      # The Dell behind the Thunderbolt dock, which replaces its name.
      dellDocked = "Invalid Vendor Codename - RTK Display demoset-1";
      portable = "Unknown Unknown Unknown";

      niriDesk = lib.getExe inputs.common.packages.${pkgs.stdenv.hostPlatform.system}.niri-desk;
    in
    {
      key = "nixos-config.modules.home.furfur-binarin";

      imports = [
        inputs.common.homeModules.herdr-app
        inputs.common.homeModules.swl
        inputs.common.homeModules.niri-kanshi
      ];

      programs.herdr-app.instances = {
        sl = "Swan Lake";
        bk = "BK";
        fc = "FC";
      };
      # mods/, themes/ and layouts/ are shared by the module; settings.json
      # links to this checkout, so UI changes land in git.
      programs.herdr-app.settings = {
        checkout = "nixos-config";
        source = "files/herdr-app/settings.json";
        fallback = self.lib.self.file "herdr-app/settings.json";
      };
      # The swan-lake UI (common's herdr-app `ui`: host tags, prefix keymaps,
      # keys.json, ...), linked from the swan-lake-common checkout so edits
      # apply live.
      home.localCheckoutLinks.checkouts.swan-lake-common = lib.mkDefault "${config.home.homeDirectory}/personal-workspace/swan-lake-umbrella/swan-lake-common";
      programs.herdr-app.ui = {
        enable = true;
        checkout = "swan-lake-common";
        hostTags = {
          local = {
            alias = "local";
            color = "ansi2";
          };
          claude-nixos-config = {
            alias = "cnc";
            color = "ansi5";
          };
          zwaansnavel = {
            alias = "zn";
            color = "ansi3";
          };
          db3 = {
            alias = "db3";
            color = "ansi4";
          };
          focalor = {
            alias = "foc";
            color = "ansi6";
          };
        };
      };

      home.sessionVariables.CHROME_PROXY = "socks5://localhost:3128";

      binarin-ssh.viaMurmur = true;
      swanLake.git.preferSsh = true;

      # Cap the user app.slice (parent of app-shitty_shit.slice and
      # app-herdr.slice) at 70% soft / 75% hard of physical memory, leaving
      # room for niri (session.slice), the ZFS ARC and zram's compressed pages,
      # none of which are charged to it. It may swap to zram.
      xdg.configFile."systemd/user/app.slice.d/limits.conf".text = ''
        [Slice]
        MemoryHigh=70%
        MemoryMax=75%
      '';

      programs.waybar.battery = {
        enable = true;
        name = "BAT1";
      };

      # Output positions and scales per desk. Per-output layout settings stay
      # in niri's dynamic-outputs.kdl.
      services.kanshi = {
        settings = [
          {
            profile.name = "laptop";
            profile.outputs = [
              {
                criteria = laptop;
                scale = 2.0;
                position = "0,0";
              }
            ];
            profile.exec = [ "${niriDesk} desk ${lib.escapeShellArgs [ "--main" laptop ]}" ];
          }
          {
            profile.name = "dell";
            profile.outputs = [
              {
                criteria = dell;
                scale = 1.25;
                position = "0,0";
              }
              {
                criteria = laptop;
                scale = 2.0;
                position = "1328,1728";
              }
            ];
            profile.exec = [
              "${niriDesk} desk ${
                lib.escapeShellArgs [
                  "--main"
                  dell
                  "--laptop"
                  laptop
                ]
              }"
            ];
          }
          {
            # Dell on top, the portable monitor below it on the left, the
            # laptop on the right.
            profile.name = "dock";
            profile.outputs = [
              {
                criteria = dellDocked;
                scale = 1.25;
                position = "0,0";
              }
              {
                criteria = portable;
                scale = 2.4;
                position = "528,1728";
              }
              {
                criteria = laptop;
                scale = 2.0;
                position = "2128,1728";
              }
            ];
            profile.exec = [
              "${niriDesk} desk ${
                lib.escapeShellArgs [
                  "--main"
                  dellDocked
                  "--laptop"
                  laptop
                  "--third"
                  portable
                ]
              }"
            ];
          }
        ];
      };
    };

}
