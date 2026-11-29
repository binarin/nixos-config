{ self, ... }:
let
  selfLib = self.lib.self;
in
{
  flake.homeModules.git =
    {
      pkgs,
      config,
      osConfig,
      ...
    }:
    {
      key = "nixos-config.modules.home.git";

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
