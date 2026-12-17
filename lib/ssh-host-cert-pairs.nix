{
  lib,
  root,
  requiredHosts,
}:
let
  varsRoot = "${root}/vars/per-machine";
  certName = "ssh.id_ed25519-cert.pub";
  keyName = "ssh.id_ed25519.pub";
  certType = "ssh-ed25519-cert-v01@openssh.com";
  keyType = "ssh-ed25519";

  # Check each component in its parent before descending. In particular,
  # readFile must never follow a link out of a public Clan var.
  readSubdir =
    path: type:
    if type == null then
      { }
    else if type == "directory" then
      builtins.readDir path
    else
      throw "SSH host certificates: expected a directory at ${lib.removePrefix "${root}/" path}";
  vars = readSubdir "${root}/vars" ((builtins.readDir root).vars or null);
  hosts = readSubdir varsRoot (vars.per-machine or null);

  readPublicLine =
    path: type:
    let
      # Pass only the key type and public wire blob on to the build. Do not
      # transfer comments, unrelated files, or contents with a different header.
      fields = builtins.match "${lib.escapeRegex type}[ \t]+([A-Za-z0-9+/]+={0,2})([ \t][^\r\n]*)?\r?\n?" (
        builtins.readFile path
      );
    in
    if fields == null then null else "${type} ${builtins.head fields}\n";

  checkHost =
    host:
    let
      hostDir = "${varsRoot}/${host}";
      hostType = hosts.${host} or null;
      required = builtins.elem host requiredHosts;
      entries = if hostType == "directory" then builtins.readDir hostDir else { };
      certDir = "${hostDir}/openssh-cert";
      certDirType = entries.openssh-cert or null;
      certEntries = if certDirType == "directory" then builtins.readDir certDir else { };
      certEntryType = certEntries.${certName} or null;
      certVar = "${certDir}/${certName}";
      keyDir = "${hostDir}/openssh";
      keyVar = "${keyDir}/${keyName}";
      hasRegularValue = dir: ((builtins.readDir dir).value or null) == "regular";
      keyEntries = if (entries.openssh or null) == "directory" then builtins.readDir keyDir else { };
      certificate = readPublicLine "${certVar}/value" certType;
      publicKey = readPublicLine "${keyVar}/value" keyType;
    in
    if hostType == "symlink" || (required && hostType != null && hostType != "directory") then
      { error = "expected a regular host directory (no symlinks)"; }
    else if certDirType != null && certDirType != "directory" then
      { error = "expected an openssh-cert directory (no symlinks)"; }
    else if
      builtins.removeAttrs certEntries [
        ".validation-hash"
        certName
      ] != { }
    then
      { error = "unexpected certificate name in openssh-cert (expected ${certName})"; }
    else if certEntryType == null then
      if required then { error = "missing required SSH host certificate (${certName}/value)"; } else null
    else if certEntryType != "directory" || !hasRegularValue certVar then
      { error = "expected a regular SSH host certificate value (${certName}/value; no symlinks)"; }
    else if (keyEntries.${keyName} or null) != "directory" || !hasRegularValue keyVar then
      { error = "missing or non-regular matching SSH host public key (${keyName}/value; no symlinks)"; }
    else if certificate == null then
      { error = "malformed Ed25519 SSH host certificate"; }
    else if publicKey == null then
      { error = "malformed Ed25519 SSH host public key"; }
    else
      { inherit certificate publicKey; };
in
lib.filterAttrs (_: pair: pair != null) (
  lib.genAttrs (lib.unique (builtins.attrNames hosts ++ requiredHosts)) checkHost
)
