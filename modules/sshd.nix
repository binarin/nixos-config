{ inputs, ... }:
{
  # Keys, trust roles and the principal policy come from common's ssh-trust
  # modules, the sshd defaults from common's sshd-policy; system-manager hosts
  # use common's systemModules.sshd.
  flake.nixosModules.sshd =
    { ... }:
    {
      key = "nixos-config.modules.nixos.sshd";

      imports = [
        inputs.common.modules.nixos.ssh-trust
        inputs.common.modules.generic.sshd-policy
      ];

      config = {
        networking.firewall.allowedTCPPorts = [ 22 ];

        services.openssh.enable = true;
        services.openssh.authorizedKeysInHomedir = false;
      };
    };
}
