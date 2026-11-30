{ pkgs, ... }:
{
  services.actual = {
    enable = true;
    package = pkgs.unstable.actual-server;
    settings.port = 13692;
  };
}
