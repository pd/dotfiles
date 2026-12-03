{ lib, pkgs, ... }:
let
  key = "/etc/age/key";
  age-keygen = lib.getExe' pkgs.pd.age "age-keygen";
in
{
  system.activationScripts.preActivation.text = ''
    if [ ! -f ${key} ]; then
      install -d -m 0700 ${builtins.dirOf key}
      ${age-keygen} -pq -o ${key}
    fi
  '';

  age.ageBin = lib.getExe pkgs.pd.age;
  age.identityPaths = [ key ];
}
