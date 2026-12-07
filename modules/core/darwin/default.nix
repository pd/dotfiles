{ pkgs, ... }:
{
  imports = [
    ../.
    ./agenix.nix
    ./homebrew.nix
    ./ula.nix
  ];

  environment.shells = [ pkgs.zsh ];
  environment.systemPackages = [ pkgs.ghostty-bin.terminfo ];

  security.sudo.extraConfig = ''
    %admin ALL = (ALL) NOPASSWD: ALL
  '';
}
