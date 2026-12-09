{
  # The work machines' zsh settings, which common's modules leave out.
  # Imported just after common's standalone-home-manager-zsh: sibling imports'
  # definitions merge last-first, so the line stays at the start of its envExtra.
  flake.homeModules.work-zsh = {
    key = "nixos-config.modules.home.work-zsh";
    programs.zsh.envExtra = ''
      export BK_OTEL_ENABLED=false
    '';
  };
}
