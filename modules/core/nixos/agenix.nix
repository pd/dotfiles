{
  config,
  lib,
  pkgs,
  ...
}:
{
  # simplified transition from sops-nix
  options.age.secrets = lib.mkOption {
    type = lib.types.attrsOf (
      lib.types.submodule (
        { name, ... }:
        {
          config.file = lib.mkDefault ../../../hosts/${config.networking.hostName}/secrets/${name}.age;
        }
      )
    );
  };

  config =
    let
      key = "/etc/age/key";
      age-keygen = lib.getExe' pkgs.age "age-keygen";
    in
    {
      system.activationScripts = {
        ageHostKey = {
          deps = [ "specialfs" ];
          text = ''
            if [ ! -f ${key} ]; then
              install -d -m 0700 ${builtins.dirOf key}
              ${age-keygen} -pq -o ${key}
            fi
          '';
        };
      };

      age.identityPaths = [
        key
        "/etc/ssh/ssh_host_ed25519_key"
      ];
    };
}
