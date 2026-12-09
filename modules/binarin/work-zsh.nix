{
  # The work machines' zsh settings, which common's modules leave out.
  flake.homeModules.work-zsh = {
    key = "nixos-config.modules.home.work-zsh";

    # Imported just after common's standalone-home-manager-zsh: sibling imports'
    # definitions merge last-first, so the line stays at the start of its envExtra.
    programs.zsh.envExtra = ''
      export BK_OTEL_ENABLED=false
    '';

    programs.zsh.initContent = ''
      mbr() {
        local input="$1"
        if [[ -z "$input" ]]; then
          echo >&2 "Usage: mbr <branch-name>"
          return 1
        fi

        local bare=/usr/local/git_tree/keep/main-primary.bare
        local branch dir_suffix

        if [[ "$input" == */* ]]; then
          branch="$input"
        else
          branch="allebedev/$input"
        fi

        # strip prefix before first /, replace subsequent / with --
        dir_suffix="''${branch#*/}"
        dir_suffix="''${dir_suffix//\//--}"
        local wt_dir=/usr/local/git_tree/main-$dir_suffix

        if [[ ! -d "$bare" ]]; then
          echo >&2 "error: bare repo not found: $bare"
          return 1
        fi

        if [[ -d "$wt_dir" ]]; then
          echo >&2 "error: worktree directory already exists: $wt_dir"
          echo >&2 "  cd $wt_dir"
          return 1
        fi

        echo "Fetching origin..."
        git -C "$bare" fetch || { echo >&2 "error: git fetch failed"; return 1; }

        if git -C "$bare" show-ref --verify --quiet "refs/heads/$branch"; then
          git -C "$bare" worktree add "$wt_dir" "$branch" || {
            echo >&2 "error: worktree creation failed"
            return 1
          }
        else
          git -C "$bare" worktree add "$wt_dir" -b "$branch" origin/trunk --no-track || {
            echo >&2 "error: worktree creation failed"
            return 1
          }
        fi

        # A dangling link makes pi fall back to the repo's AGENTS.md without a word.
        local agents_override=/usr/local/git_tree/bk-tracker/.agent-context/workflow-injector.md
        if [[ ! -f "$agents_override" ]]; then
          echo >&2 "warning: $agents_override is missing, AGENTS.override.md will be a dangling link"
        fi
        ln -sfn "$agents_override" "$wt_dir/AGENTS.override.md"

        cd "$wt_dir"
      }
    '';
  };
}
