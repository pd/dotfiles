{
  config,
  lib,
  pkgs,
  ...
}:
let
  key = "${config.xdg.configHome}/age/key";
  age-keygen = lib.getExe' pkgs.age "age-keygen";
in
{
  home.activation.ageKey = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
    if [ ! -f ${key} ]; then
      run install -d -m 0700 ${builtins.dirOf key}
      run ${age-keygen} -pq -o ${key}
    fi
  '';

  age.identityPaths = [
    key
    "${config.home.homeDirectory}/.ssh/id_ed25519"
  ];
}
