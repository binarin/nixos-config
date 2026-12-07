{
  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (inputs.import-tree ./modules);

  inputs = {
    arion = {
      url = "github:hercules-ci/arion";
      inputs = {
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
      };
    };
    clan-core = {
      url = "git+https://git.clan.lol/clan/clan-core";
      inputs = {
        disko.follows = "disko";
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
        sops-nix.follows = "sops-nix";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    # Canonical promoted common input; deliberate upgrades use nix flake update common.
    common.url = "github:binarin/swan-lake-common/swan-lake-current";
    deploy-rs = {
      url = "github:serokell/deploy-rs";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    direnv-instant = {
      url = "github:Mic92/direnv-instant";
      inputs = {
        flake-parts.follows = "flake-parts";
        nixpkgs.follows = "nixpkgs";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    disko.follows = "common/disko";
    emacs-overlay.follows = "common/emacs-overlay";
    emacs-tramp-rpc.follows = "common/emacs-tramp-rpc";
    flake-compat.url = "github:NixOS/flake-compat";
    flake-parts.follows = "common/flake-parts";
    home-manager.follows = "common/home-manager";
    import-tree.follows = "common/import-tree";
    lan-mouse.url = "github:feschber/lan-mouse";
    nci = {
      url = "github:90-008/nix-cargo-integration";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    niks3 = {
      url = "github:Mic92/niks3";
      inputs = {
        nixpkgs.follows = "nixpkgs";
        treefmt-nix.follows = "treefmt-nix";
      };
    };
    nix-bindings-rust = {
      url = "github:nixops4/nix-bindings-rust";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixgl = {
      url = "github:nix-community/nixgl";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixos-raspberrypi = {
      url = "github:nvmd/nixos-raspberrypi/develop";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixos-wsl = {
      url = "github:nix-community/NixOS-WSL/main";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    nixpkgs.follows = "common/nixpkgs";
    nixpkgs-unstable.follows = "common/nixpkgs-unstable";
    pre-commit-hooks.url = "github:cachix/git-hooks.nix";
    sops-nix.follows = "common/sops-nix";
    srvos = {
      url = "github:nix-community/srvos";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    system-manager = {
      # No release-26.11 yet; release-26.05 collides with nixpkgs 26.11's
      # nix.nix (both declare nix.enable).
      url = "github:numtide/system-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    treefmt-nix.url = "github:numtide/treefmt-nix";
    wprintidle-c = {
      url = "github:devrintalen/wprintidle-c";
      flake = false;
    };
    impermanence.follows = "common/impermanence";
    nix-index-database.follows = "common/nix-index-database";
    nixos-hardware.follows = "common/nixos-hardware";
    stylix.follows = "common/stylix";
  };
}
