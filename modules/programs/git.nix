{ self, ... }:
let
  selfLib = self.lib.self;
in
{
  flake.homeModules.git =
    {
      pkgs,
      lib,
      config,
      osConfig,
      ...
    }:
    {
      key = "nixos-config.modules.home.git";

      options.nixos-config.git.preferSsh = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = ''
          Rewrite https://forgejo.lynx-lizard.ts.net/ and https://github.com/
          URLs to SSH (git@host:) for fetch and push. Repositories and
          trackers keep their HTTPS spelling; only the transport changes.
          For desktops with an SSH key; agent hosts use HTTPS with a token.
        '';
      };

      config = {
        home.shellAliases = {
          g = "git";
        };
        home.packages = [
          # pkgs.git-filter-tree - not packaged yet
        ];

        programs.delta.enable = true;
        programs.delta.enableGitIntegration = true;

        programs.git = {
          enable = true;
          package = if osConfig.services.graphical-desktop.enable then pkgs.gitFull else pkgs.git;
          ignores = [
            "AGENTS.override.md"
            ".envrc.local"
          ];
          settings = {
            column.ui = "auto";
            branch.sort = "-committerdate";
            tag.sort = "version:refname";
            diff.algorithm = "histogram";
            diff.mnemonicPrefix = true;

            fetch.prune = true;
            fetch.pruneTags = true;
            fetch.all = true;
            help.autocorrect = "prompt";

            core = {
              autocrlf = false;
            };
            url = {
              "git@github.com:binarin/" = {
                insteadOf = "gh:";
                pushInsteadOf = "gh:";
              };
              "git@forgejo.lynx-lizard.ts.net:binarin/" = {
                insteadOf = "fj:";
                pushInsteadOf = "fj:";
              };
            }
            // lib.optionalAttrs config.nixos-config.git.preferSsh {
              "git@forgejo.lynx-lizard.ts.net:".insteadOf = "https://forgejo.lynx-lizard.ts.net/";
              "git@github.com:".insteadOf = "https://github.com/";
            };
            commit.verbose = true;
            commit.template = "${selfLib.file "git-commit-template.txt"}";
            rerere.enabled = true;
            rerere.autoupdate = true;
            merge.conflictstyle = "zdiff3";

            "delta \"decorations\"" = {
              commit-decoration-style = "bold yellow box ul";
              file-style = "bold yellow ul";
              file-decoration-style = "none";
            };
            "diff \"perl\"" = {
              xfuncname = "^((has|sub).*)$";
            };
            init = {
              defaultBranch = "master";
            };
          };
        };
      };
    };

  flake.nixosModules.git =
    { ... }:
    {
      key = "nixos-config.modules.nixos.git";
      programs.git.enable = true;
    };

}
