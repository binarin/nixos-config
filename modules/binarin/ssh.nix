{ inputs, ... }:
{
  # common's binarin-ssh, with this repo's hosts, the sops-provided ssh client
  # config and the work routing.
  flake.homeModules.binarin-ssh =
    {
      lib,
      config,
      ...
    }:
    let
      sshHosts = {
        pi-box = {
          overrides = {
            "colors-dark.background" = "001800";
          };
        };
        murmur = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "001800";
          };
        };
        "db.k.b" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "180000";
          };
        };
        "db2.k.b" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "180000";
          };
        };
        "db3.k.b" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "180000";
          };
        };
        "bk.k.b" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "180000";
          };
        };
        "fc.k.b" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "180000";
          };
        };
        "zeroclaw" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "001800";
          };
        };
        "focalor" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "002000";
          };
        };
        "zwaansnavel" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "001800";
          };
        };
        "claude-nixos-config" = {
          remoteShell = "ssh -t";
          overrides = {
            "colors-dark.background" = "001800";
          };
        };
      };
    in
    {
      key = "nixos-config.modules.home.binarin-ssh";

      imports = [ inputs.common.homeModules.binarin-ssh ];

      options.binarin-ssh.viaMurmur = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Route work traffic through murmur. Must stay false on murmur itself,
          where it would be a self-proxy loop.
        '';
      };

      config = {
        swanLake.ssh.desktopHosts = sshHosts;

        programs.ssh = {
          includes = [
            "/run/secrets/ssh-local-common"
            "/run/secrets/ssh-local-offsite"
          ];

          settings = {
            # Keys must carry their own "Match "/"Host " prefix: home-manager
            # only uses the key literally when it starts with one, and otherwise
            # prepends "Host ". Without it, "originalhost *.k.b" renders as
            # `Host originalhost *.k.b`, which also matches a host named
            # "originalhost".
            "Match originalhost *.k.b" = {
              ForwardAgent = true;
              ControlMaster = "auto";
              ControlPersist = "yes";
            };
          }
          // lib.optionalAttrs config.binarin-ssh.viaMurmur {
            # Log in with murmur's own agent (its certificate only), forward
            # the work agent. The work hosts beyond murmur cannot parse the
            # murmur certificate, and one unparsable identity fails their
            # whole agent identity list.
            "Match originalhost murmur" = {
              IdentityAgent = "~/.ssh/ssh-agent-murmur.socket";
              ForwardAgent = "~/.ssh/ssh-agent-alt-1.socket";
              ControlMaster = "auto";
              ControlPersist = "yes";
              Hostname = "murmur-wifi.home.binarin.info";
              User = "allebedev";
            };

            # Also as a ProxyJump, where the jump would otherwise inherit
            # the IdentityAgent of the host behind it.
            "Match host murmur-wifi.home.binarin.info" = {
              User = "allebedev";
              IdentityAgent = "~/.ssh/ssh-agent-murmur.socket";
            };
          };
        };
      };
    };
}
