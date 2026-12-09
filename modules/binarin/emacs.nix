{ inputs, ... }:
{
  # Emacs package, config and modules live in common.
  flake.overlays.my-emacs = inputs.common.overlays.my-emacs;
  flake.nixosModules.emacs = inputs.common.nixosModules.emacs;
  flake.homeModules.emacs = inputs.common.homeModules.emacs;

  # This repo's values for common's emacs config: the work org file on murmur
  # and the asset-tag host name murmur's home is also local on. Imported beside
  # common's emacs module.
  flake.homeModules.emacs-local = {
    key = "nixos-config.modules.home.emacs-local";
    swanLake.emacs.variables = {
      "b/murmur-asset-tag-regexp" = ''(rx bos "LL" (* nonl) "44" eos)'';
      "b/work-org-file" = ''"org/bkng.org"'';
    };
  };
}
