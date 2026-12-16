{
  config,
  inputs,
  lib,
  self,
  ...
}:
let
  projectPairs = import ../lib/ssh-host-cert-pairs.nix;
  inventory = config.flake.clan.inventory;
  sshd = import inputs.clan-core.clan.modules.sshd { inherit lib; };
  # Resolve the built-in Clan sshd server role's membership and settings
  # without evaluating any NixOS systems or the contents of Clan secrets.
  requiredBy =
    instance:
    let
      role = instance.roles.server;
    in
    builtins.filter (
      host:
      let
        tags = inventory.machines.${host}.tags or [ ];
        matchingTags = lib.filterAttrs (tag: _: builtins.elem tag tags) role.tags;
        settings = lib.evalModules {
          specialArgs.meta = inventory.meta;
          modules = [
            sshd.roles.server.interface
            role.settings
            (role.machines.${host}.settings or { })
          ]
          ++ lib.mapAttrsToList (_: tag: tag.settings) matchingTags;
        };
      in
      (role.machines ? ${host} || matchingTags != { }) && settings.config.certificate.enable
    ) (builtins.attrNames (role.machines // inventory.machines));
  requiredHosts = lib.concatMap requiredBy (
    builtins.filter (
      instance: instance.module.name == "sshd" && instance.module.input == null && instance.roles ? server
    ) (builtins.attrValues inventory.instances)
  );
  pairs = projectPairs {
    inherit lib requiredHosts;
    root = self.outPath;
  };

  # Both fixture keys and the certificate are from existing public vars.
  fixtureRoot = toString ../tests/fixtures/ssh-host-cert-pairs;
  fixtureArgs = {
    inherit lib;
    root = fixtureRoot;
    requiredHosts = [ "matching" ];
  };
  fixture = projectPairs fixtureArgs;
  missingCert = projectPairs (
    fixtureArgs
    // {
      requiredHosts = [
        "matching"
        "raw-only"
      ];
    }
  );
  mismatch.matching = fixture.matching // {
    publicKey = builtins.readFile "${fixtureRoot}/vars/per-machine/raw-only/openssh/ssh.id_ed25519.pub/value";
  };
  malformed.matching = fixture.matching // {
    certificate = "ssh-ed25519-cert-v01@openssh.com AAAA\n";
  };
in
{
  perSystem =
    { pkgs, ... }:
    let
      manifest =
        name: data:
        # The builder needs only projected public records and diagnostics, not
        # the source tree from which those strings were read.
        pkgs.writeText "${name}.json" (builtins.unsafeDiscardStringContext (builtins.toJSON data));
    in
    {
      tests.ssh-host-cert-pairs =
        pkgs.runCommand "ssh-host-cert-pairs"
          {
            nativeBuildInputs = [
              pkgs.openssh
              pkgs.python3
            ];
          }
          ''
            export LC_ALL=C
            check() { python3 ${../scripts/check-ssh-host-cert-pairs.py} "$1"; }
            expect_failure() {
              if check "$1" > actual 2>&1; then
                echo "SSH host certificate fixture unexpectedly passed" >&2
                exit 1
              fi
              printf '%s\n' "$2" > expected
              diff -u expected actual
            }
            check ${manifest "matching-host-cert-fixture" fixture} > actual
            echo 'SSH host certificate pairs checked: 1' > expected
            diff -u expected actual
            expect_failure ${manifest "mismatched-host-cert-fixture" mismatch} \
              "'matching': SSH host certificate fingerprint does not match the SSH host public key"
            expect_failure ${manifest "missing-host-cert-fixture" missingCert} \
              "'raw-only': missing required SSH host certificate (ssh.id_ed25519-cert.pub/value)"
            expect_failure ${manifest "malformed-host-cert-fixture" malformed} \
              "'matching': malformed Ed25519 SSH host certificate"
            echo 'SSH host certificate fixtures passed'

            check ${manifest "ssh-host-cert-pairs" pairs}
            touch "$out"
          '';
    };
}
