{ inputs, ... }:
{
  # common's binarin-ssh, with this repo's hosts.
  flake.homeModules.binarin-ssh =
    { ... }:
    let
      sshHosts = {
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
      };
    };
}
