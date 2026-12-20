{ inputs, lib, ... }:
let
  # The public cache's writer accepts this repository's master OIDC tokens,
  # so a workflow that can get one must never unlock git-crypt: its jobs
  # could push plaintext. cache.yaml publishes, with the locked common's
  # publish-ci-cache, which must audit a git-crypt repository's roots;
  # qdevice.yaml unlocks.
  dir = ../.forgejo/workflows;
  workflows = lib.attrNames (
    lib.filterAttrs (name: type: type == "regular" && lib.hasSuffix ".yaml" name) (builtins.readDir dir)
  );
  text = name: builtins.readFile (dir + "/${name}");
  oidc = lib.filter (name: lib.hasInfix "enable-openid-connect: true" (text name)) workflows;
  unlocks =
    name:
    lib.any (marker: lib.hasInfix marker (text name)) [
      "git-crypt-unlock"
      "GIT_CRYPT_KEY"
      "crypt unlock"
    ];
  problems =
    lib.optional (!lib.elem "cache.yaml" oidc) "cache.yaml gets no OIDC token"
    ++ lib.optional (
      !builtins.pathExists (inputs.common + "/tools/publish-ci-cache/git_crypt_audit.py")
    ) "common's publish-ci-cache has no git-crypt audit"
    ++ map (name: "${name} gets OIDC tokens and unlocks git-crypt") (lib.filter unlocks oidc);
in
{
  perSystem =
    { pkgs, ... }:
    {
      tests.cache-publication-locked =
        assert lib.assertMsg (problems == [ ]) "cache-publication-locked: ${lib.concatStringsSep "; " problems}";
        pkgs.runCommand "cache-publication-locked" { } ''
          echo 'OIDC workflows: ${lib.concatStringsSep " " oidc}' > $out
        '';
    };
}
