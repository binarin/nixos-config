{ self, inputs, ... }:
{
  # apps.swl from the locked common. CI runs the same swl without evaluating
  # this flake: `nix run --no-write-lock-file --inputs-from . common#swl`.
  imports = [ inputs.common.flakeModules.swl ];

  perSystem =
    {
      self',
      inputs',
      pkgs,
      system,
      ...
    }:
    let
      selfLib = self.lib.self;

      # Environment variables to preserve when using --ignore-env with nix
      # Essential for nix operations in CI environments
      envVarsToKeep = [
        # Essential for nix operations
        "HOME"
        "USER"
        "LANG"
        "LOCALE_ARCHIVE"
        "TZDIR"
        "TERM"
        "TMPDIR"
        "TMP"
        "TEMP"
        "PATH"
        "SSL_CERT_FILE"
        "NIX_SSL_CERT_FILE"
        # Set by the git-crypt-unlock action
        "NIX_CACHE_HOME"
        # XDG Base Directory Specification
        "XDG_CACHE_HOME"
        "XDG_CONFIG_HOME"
        "XDG_DATA_HOME"
        "XDG_STATE_HOME"
        "XDG_RUNTIME_DIR"
        # XDG User Directories
        "XDG_DESKTOP_DIR"
        "XDG_DOCUMENTS_DIR"
        "XDG_DOWNLOAD_DIR"
        "XDG_MUSIC_DIR"
        "XDG_PICTURES_DIR"
        "XDG_PUBLICSHARE_DIR"
        "XDG_TEMPLATES_DIR"
        "XDG_VIDEOS_DIR"
      ];

      envKeepFlags = pkgs.lib.concatMapStringsSep " " (v: "-k ${v}") envVarsToKeep;

      # The nix on PATH, so that a wrapper put there (the `swl ci env` one,
      # which adds swl.toml's --override-input) applies; this flake's nix
      # when there is none.
      nixOnPath = "nix=$(type -P nix) || nix=${pkgs.nix}/bin/nix";

      env-aware-nix-run = pkgs.writeShellScriptBin "env-aware-nix-run" ''
        # Wrapper for 'nix run --ignore-env' that preserves essential environment variables
        # Used in CI to get reproducible builds while keeping vars nix needs (HOME, XDG_*, etc.)
        ${nixOnPath}
        exec "$nix" run --ignore-env ${envKeepFlags} "$@"
      '';

      env-aware-nix-develop = pkgs.writeShellScriptBin "env-aware-nix-develop" ''
        # Wrapper for 'nix develop --ignore-environment' that preserves essential environment variables
        # Used in CI to get reproducible builds while keeping vars nix needs (HOME, XDG_*, etc.)
        ${nixOnPath}
        exec "$nix" develop --ignore-environment ${envKeepFlags} "$@"
      '';

      ncfRuntimeDeps = with pkgs; [
        nix-output-monitor # nom for nicer build output
        git
        inputs'.common.packages.git-crypt-patched
        openssh # ssh-keygen
        age # age-keygen
        sops
        ssh-to-age
        yamlfmt
        apg
        (self.lib.deployRsFor pkgs).deploy-rs # For ncf deploy commands
        libarchive # bsdtar for efficient tarball manipulation
        zstd # Fast compression for LXC tarballs
        pv # Progress monitoring for data pipelines
        fzf # Interactive selection for ncf ts auth-key
      ];

      ncf = pkgs.python3.pkgs.buildPythonApplication {
        pname = "ncf";
        version = "0.1.0";
        format = "pyproject";

        src = ../tools/ncf;

        nativeBuildInputs = [ pkgs.makeWrapper ];

        build-system = [ pkgs.python3.pkgs.setuptools ];

        dependencies = with pkgs.python3.pkgs; [
          pyyaml
          typer
          rich
          ruamel-yaml
          pydantic
          gitpython
          jinja2
          tomlkit
          proxmoxer
          paramiko
          inputs'.clan-core.packages.clan-cli
        ];

        postFixup = ''
          wrapProgram $out/bin/ncf \
            --prefix PATH : ${pkgs.lib.makeBinPath ncfRuntimeDeps}
        '';

        # The tarball tests run bsdtar and tar with zstd and xz.
        nativeCheckInputs = [
          pkgs.python3.pkgs.pytestCheckHook
          pkgs.libarchive
          pkgs.zstd
          pkgs.xz
        ];
        # It checks the dev shell's PATH, not the package: the workflow
        # tool-tests.yaml runs it there.
        disabledTestPaths = [ "tests/test_external_deps.py" ];
      };

      ncfPythonEnv = pkgs.python3.withPackages (ps: ncf.dependencies ++ [ ps.pytest ]);

      # Grafana Foundation SDK for dashboard generation
      grafana-foundation-sdk = pkgs.python3.pkgs.buildPythonPackage {
        pname = "grafana-foundation-sdk";
        version = "11.6.0";
        format = "wheel";

        src = pkgs.fetchurl {
          url = "https://files.pythonhosted.org/packages/ef/82/16606327d24855f90a2fcbff735c8dd2cc9e3d7db71676cb65c3293a7083/grafana_foundation_sdk-1769699379%2111.6.0-py3-none-any.whl";
          hash = "sha256-kteoFE66D6gC5yj7cOY9dLBW+xGV/xFtgSrXpMz6Xso=";
          name = "grafana_foundation_sdk-11.6.0-py3-none-any.whl";
        };

        pythonImportsCheck = [ "grafana_foundation_sdk" ];
      };

      # Monitoring tool for generating Grafana dashboards
      monitoring = pkgs.python3.pkgs.buildPythonApplication {
        pname = "monitoring";
        version = "0.1.0";
        format = "pyproject";

        src = ../monitoring;

        build-system = [ pkgs.python3.pkgs.setuptools ];

        dependencies = [
          grafana-foundation-sdk
          pkgs.python3.pkgs.pyyaml
        ];

        pythonImportsCheck = [ "monitoring" ];
        nativeCheckInputs = [ pkgs.python3.pkgs.pytestCheckHook ];
      };

      monitoringPythonEnv = pkgs.python3.withPackages (ps: [
        grafana-foundation-sdk
        ps.pyyaml
      ]);

    in
    {
      packages.common-workflow = inputs.common.packages.${system}.common-workflow;
      apps.check-common-pin = {
        type = "app";
        meta.description = "Require the canonical promoted common pin";
        program = "${self'.packages.common-workflow}/bin/check-common-pin";
      };
      packages.ncf = ncf;
      packages.monitoring = monitoring;
      packages.env-aware-nix-run = env-aware-nix-run;
      packages.env-aware-nix-develop = env-aware-nix-develop;

      devShells.default = pkgs.mkShell {
        name = "nixos-unified-template-shell";
        meta.description = "Shell environment for modifying this Nix configuration";
        packages =
          with pkgs;
          [
            self'.formatter
            self'.packages.common-workflow
            # The locked common's swl; in a swl workspace that overrides
            # common, the swl of its common checkout.
            inputs'.common.packages.swl
            pre-commit
            rsync
            s3cmd
            just
            nixd
            nixfmt
            dnscontrol
            inputs'.clan-core.packages.clan-cli
            gcx
            # (terraform_1.withPlugins (p: with p; [ dmacvicar_libvirt ])) # too expensive to build
            cloud-init
            ansible
            ansible-lint
            # For check-arion-images script
            jq
            curl
            # For ncf tool
            ncf
            ncfPythonEnv
            # For nct tool
            self'.packages.nct
            # For monitoring dashboards
            monitoring
            monitoringPythonEnv
            grafanactl
          ]
          ++ ncfRuntimeDeps;
        shellHook = ''
          export PYTHONPATH="$PWD/tools/ncf:$PWD/monitoring:$PYTHONPATH"
        '';
      };
    };
}
