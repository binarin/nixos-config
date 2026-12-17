"""Compare projected Clan SSH host certificates and public keys with OpenSSH."""

import json
import re
import subprocess
import sys


def ssh_keygen(flag, public_line):
    # Use stdin, not an SSH var path. Neither OpenSSH's diagnostics nor its
    # certificate metadata should reach the CI log.
    result = subprocess.run(
        ["ssh-keygen", flag, "-E", "sha256", "-f", "/dev/stdin"],
        input=public_line.encode("ascii"),
        stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL,
    )
    return (
        result.stdout.decode("ascii", errors="replace")
        if result.returncode == 0
        else ""
    )


def pair_error(pair):
    if "error" in pair:
        return pair["error"]

    cert = ssh_keygen("-L", pair["certificate"])
    if not re.search(
        r"^[ \t]+Type: ssh-ed25519-cert-v01@openssh\.com host certificate$", cert, re.M
    ):
        return "malformed Ed25519 SSH host certificate"
    # This is the certified subject key, not the signing CA.
    subject = re.search(
        r"^[ \t]+Public key: ED25519-CERT (SHA256:[+/\w]+)$", cert, re.M
    )
    if not subject:
        return "malformed Ed25519 SSH host certificate"

    key = ssh_keygen("-l", pair["publicKey"])
    fingerprint = re.fullmatch(r"256 (SHA256:[+/\w]+) [^\n]* \(ED25519\)\n", key)
    if not fingerprint:
        return "malformed Ed25519 SSH host public key"
    if subject[1] != fingerprint[1]:
        return "SSH host certificate fingerprint does not match the SSH host public key"
    return None


def main(manifest):
    failed = False
    pairs = json.load(manifest)
    for host, pair in sorted(pairs.items()):
        if error := pair_error(pair):
            print(f"{host!r}: {error}", file=sys.stderr)
            failed = True
    if not failed:
        print(f"SSH host certificate pairs checked: {len(pairs)}")
    return int(failed)


if __name__ == "__main__":
    with open(sys.argv[1], encoding="utf-8") as manifest:
        sys.exit(main(manifest))
