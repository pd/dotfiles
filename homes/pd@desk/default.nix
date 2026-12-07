{
  config,
  inputs,
  pkgs,
  ...
}:
{
  imports = [
    ../pd
    "${inputs.private}/pd@desk"
    ./wm.nix
    ./music.nix
  ];

  home.stateVersion = "26.05";

  programs.firefox = {
    enable = true;
    configPath = "${config.xdg.configHome}/mozilla/firefox";
  };

  home.packages =
    with pkgs;
    [
      discord # god help me
      pavucontrol # audio
      pinta # remedial image editing
      screen
      tigervnc # `vncviewer mini.home`. ugly but works.
      zoom-us
    ]
    ++ (with unstable; [
      bitwarden-desktop
      signal-desktop
      slack
    ]);

  # desk is only linux box that isn't headless
  programs.nixvim.clipboard.providers.wl-copy.enable = true;
}
