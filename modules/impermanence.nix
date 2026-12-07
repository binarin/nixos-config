{
  self,
  inputs,
  ...
}:
{
  # common's impermanence, plus what it needs from this repo's base layer: the
  # sops age key and the ssh host keys under /persist, and clan's secret upload
  # directory on clan machines.
  flake.nixosModules.impermanence =
    {
      lib,
      config,
      specialArgs,
      ...
    }:
    {
      key = "nixos-config.modules.nixos.impermanence";
      imports = [
        inputs.common.nixosModules.impermanence
        self.nixosModules.sops
        self.nixosModules.home-manager
      ];

      config = lib.mkIf config.impermanence.enable (
        lib.mkMerge [
          {
            home-manager.sharedModules = [
              self.homeModules.impermanence
            ];

            sops.age.sshKeyPaths = lib.mkForce [ "/persist/ssh/ssh_host_ed25519_key" ];

            services.openssh = lib.mkIf (!(specialArgs ? clan-core)) {
              enable = true;
              hostKeys = [
                {
                  path = "/persist/ssh/ssh_host_ed25519_key";
                  type = "ed25519";
                }
                {
                  path = "/persist/ssh/ssh_host_rsa_key";
                  type = "rsa";
                  bits = 4096;
                }
                {
                  path = "/persist/ssh/ssh_host_ecdsa_key";
                  type = "ecdsa";
                }
              ];
            };
          }
          (
            if specialArgs ? clan-core then
              {
                clan.core.vars.sops.secretUploadDirectory = "/persist/var/lib/sops-nix";
              }
            else
              { }
          )
        ]
      );
    };

  flake.homeModules.impermanence = {
    key = "nixos-config.modules.home.impermanence";
    imports = [
      inputs.common.homeModules.impermanence
      self.homeModules.sops
    ];
  };
}
