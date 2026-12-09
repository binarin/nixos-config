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
          };
        };
      };
    };
}
