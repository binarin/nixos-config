General
=======

- Never search for source code in /nix/store/ without permission. Also,
  a lot of nix-related source-code is checked out in ../nix/ subdirs
  (nixpkgs, home-manager, system-manager, clan, ...)

- This is nix flake - if adding/removing new files, make nix aware of
  their existence by `git add --intent-to-add`/`git rm`. After that
  everything is auto-wired.

- This flake follows dendritic pattern, where most of .nix files are a
  flake-parts modules, exporting other types of modules, such as
  nixos/home-manager/system-manager modules.

- `flake.nix` is hand-maintained: edit input declarations there directly.
  Nine shared dependencies follow `common/<name>`. Never re-pin `common`,
  or the inputs that follow it, by hand.

Changes with swl
================

Before changing swan-lake, swan-lake-common or nixos-config, run
`swl agent-hooks show-document overview` and follow it; planning and
ticket-only work does not need it. Never make worktrees by hand, edit
`flake.lock`, push master or `swan-lake-current`, or land, merge or promote.

Emacs
=====

If you need to make emacs-related changes, read ./docs/EMACS.org

Allowed modifications
=====================

~AGENTS.md~ and files in ./docs are off limits, only humans can change
them.

Planning and progress tracking
==============================

Plan/progress .org documents live in todo/ directory. These are live
dynamic documents, so all planning/debugging/discovery/progress
information should be added/updated reasonably often.
