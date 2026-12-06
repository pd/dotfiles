{
  config,
  lib,
  hostname,
  pd,
  pkgs,
  ...
}:
let
  others = removeAttrs pd.net.ssh.hosts [ hostname ];
  hostBlock =
    name: host:
    {
      HostName = host.ssh.hostname;
      Port = host.ssh.port;
      HostKeyAlias = lib.removeSuffix "-wifi" name;
    }
    // lib.optionalAttrs (host.ssh ? user) { User = host.ssh.user; };

  hasHostKey = _: keys: keys ? host;
  toKnownHost = _: { hostNames, publicKey }: "${lib.concatStringsSep "," hostNames} ${publicKey}\n";

in
{
  options = {
    # make home-manager quack like programs.ssh.knownHosts from nixos/nix-darwin
    # probably i should just set it globally but i like it here, ah well
    ssh.knownHosts = lib.mkOption {
      type = lib.types.attrsOf (
        lib.types.submodule (
          { name, ... }:
          {
            options = {
              hostNames = lib.mkOption {
                type = lib.types.listOf lib.types.str;
                default = [ name ];
              };
              publicKey = lib.mkOption {
                type = lib.types.str;
              };
            };
          }
        )
      );
      default = { };
    };
  };

  config = {
    ssh.knownHosts =
      lib.mapAttrs (_: keys: { publicKey = keys.host; }) (lib.filterAttrs hasHostKey pd.keys)
      // {
        github = {
          hostNames = [ "github.com" ];
          publicKey = "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABgQCj7ndNxQowgcQnjshcLrqPEiiphnt+VTTvDP6mHBL9j1aNUkY4Ue1gvwnGLVlOhGeYrnZaMgRK6+PKCUXaDbC7qtbW8gIkhL7aGCsOr/C56SJMy/BCZfxd1nWzAOxSDPgVsmerOBYfNqltV9/hWCqBywINIR+5dIg6JTJ72pcEpEjcYgXkE2YEFXV1JHnsKgbLWNlhScqb2UmyRkQyytRLtL+38TGxkxCflmO+5Z8CSSNY7GidjMIZ7Q4zMjA2n1nGrlTDkzwDCsw+wqFPGQA179cnfGWOWRVruj16z6XyvxvjJwbz0wQZ75XK5tKSb7FNyeIEs4TT4jk+S4dhPeAUC5y+bDYirYgM4GC7uEnztnZyaVWQ7B381AK4Qdrwt51ZqExKbQpTUNn+EjqoTwvqNj4kqx5QUCI0ThS/YkOxJCXmPUWZbhjpCg56i+2aB6CmK2JGhn57K5mj0MNdBXA4/WnwH6XoPWJzK5Nyu2zB3nAZp+S5hpQs+p1vN1/wsjk=";
        };
      };

    home.file.".ssh/known_hosts.d/home".text = lib.concatStrings (
      lib.mapAttrsToList toKnownHost config.ssh.knownHosts
    );

    programs.ssh = {
      enable = true;
      package = pkgs.openssh;
      enableDefaultConfig = false;

      extraConfig = ''
        IdentitiesOnly yes
        IdentityFile ~/.ssh/id_ed25519
      '';

      settings = {
        "*" = {
          ForwardAgent = false;
          AddKeysToAgent = "no";
          Compression = false;
          ServerAliveInterval = 0;
          ServerAliveCountMax = 3;
          HashKnownHosts = false;
          UserKnownHostsFile = [
            "~/.ssh/known_hosts"
            "~/.ssh/known_hosts.d/home"
          ];
          ControlMaster = "no";
          ControlPath = "~/.ssh/master-%r@%n:%p";
          ControlPersist = "no";
        };
      }
      // (lib.mapAttrs hostBlock others);
    };
  };
}
