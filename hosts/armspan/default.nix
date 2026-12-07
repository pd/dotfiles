{
  pd,
  pkgs,
  ...
}:
{
  system.stateVersion = 7;
  nixpkgs.hostPlatform.system = "aarch64-darwin";

  imports = [
    ./system.nix
    ./network.nix
    ./homebrew.nix
  ];

  networking.hostName = "armspan";
  users.users.pd = {
    home = /Users/pd;
    openssh.authorizedKeys.keys = pd.keys.workstations.ssh;
  };

  networking.homeULA = {
    enable = true;
    interface = "en0";
  };

  security.pam.services.sudo_local.touchIdAuth = true;

  environment = {
    systemPackages = [
      pkgs.wireguard-go
      pkgs.wireguard-tools
      pkgs.pd.wake-desk
    ];

    variables = {
      EDITOR = "nvim";
    };
  };
}
