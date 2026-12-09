{
  lib,
  pkgs,
  ...
}:
{
  imports = [
    ./agenix.nix
    ./emacs.nix
    ./files.nix
    ./firefox.nix
    ./git.nix
    ./nvim.nix
    ./ops.nix
    ./prog.nix
    ./ssh.nix
    ./zsh.nix
  ];

  programs.home-manager.enable = true;
  programs.man.generateCaches = pkgs.stdenv.hostPlatform.isLinux;

  news = {
    display = "silent";
    entries = lib.mkForce [ ];
  };

  home.username = "pd";
  home.homeDirectory = if pkgs.stdenv.hostPlatform.isDarwin then "/Users/pd" else "/home/pd";
  home.packages =
    with pkgs;
    [
      pd.age
      pd.age-plugin-yubikey
      atproto-goat
      btop
      cfssl
      file
      genpass
      graphviz
      htop
      ipcalc
      ntfy-sh
      pwgen
      ssh-to-age
      unzip
      watchexec
      yubikey-manager
    ]
    ++ (with unstable; [
      just
      mise
      nil
      nixfmt
      postgresql
    ]);

  nix.gc = {
    automatic = true;
    options = "--delete-older-than 15d";
  };
}
