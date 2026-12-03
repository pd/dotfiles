{ lib, pkgs, ... }:
let
  key = "/etc/age/key";
  age-keygen = lib.getExe' pkgs.age "age-keygen";
in
{
  system.activationScripts.preActivation.text = ''
    if [ ! -f ${key} ]; then
      install -d -m 0700 ${builtins.dirOf key}
      ${age-keygen} -pq -o ${key}
    fi
  '';

  age.identityPaths = [
    key
    "/etc/ssh/ssh_host_ed25519_key"
  ];
}
