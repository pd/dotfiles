{ config, lib, ... }:
{
  imports = [ ../../modules/httpd ];

  age.secrets."caddy.env" = { };
  httpd = {
    enable = true;
    acmeDNS.enable = true;

    reverseProxies =
      let
        ports = lib.mapAttrs (_: toString) {
          actual = config.services.actual.settings.port;
          alertmanager = config.services.prometheus.alertmanager.port;
          filebotd = 12345;
          grafana = config.services.grafana.settings.server.http_port;
          harmonia = 5000;
          immich = config.services.immich.port;
          jellyfin = 8096;
          knot = 5555;
          koito = 4110;
          lidarr = config.services.lidarr.settings.server.port;
          multiscrobbler = 9078;
          npd = 9776;
          prom = config.services.prometheus.port;
          prowlarr = config.services.prowlarr.settings.server.port;
          qbittorrent = config.services.qbittorrent.webuiPort;
          radarr = config.services.radarr.settings.server.port;
          seerr = 5055;
          sonarr = config.services.sonarr.settings.server.port;
          synologyDSM = 5000;
        };

        # sprinkle 308s on the bare names, foo.home -> foo.home.krh.me
        withRedirects = lib.concatMapAttrs (
          name: upstream:
          if lib.hasInfix "." name then
            { ${name} = upstream; }
          else
            {
              "${name}.home.krh.me" = upstream;
              "${name}.home:80".extraConfig = "redir https://${name}.home.krh.me{uri} 308";
            }
        );
      in
      with ports;
      withRedirects {
        # to claim the wildcard cert
        "*.home.krh.me".extraConfig = "abort";

        # few on the internet
        "jf.krh.me" = "localhost:${jellyfin}";
        "npd.krh.me" = "localhost:${npd}";
        "rr.krh.me" = "localhost:${seerr}";
        "knot.krh.me" = "localhost:${knot}";

        # mostly not tho
        alerts = "localhost:${alertmanager}";
        budget = "localhost:${actual}";
        grafana = "localhost:${grafana}";
        img = "localhost:${immich}";
        jellyfin = "localhost:${jellyfin}";
        koito = "localhost:${koito}";
        lidarr = "localhost:${lidarr}";
        nix = "localhost:${harmonia}";
        prom = "localhost:${prom}";
        prowlarr = "localhost:${prowlarr}";
        radarr = "localhost:${radarr}";
        scrobbler = "localhost:${multiscrobbler}";
        seerr = "localhost:${seerr}";
        sonarr = "localhost:${sonarr}";
        store = "nas.home:${synologyDSM}";
        torrent.handlers = [
          {
            route = "/_hooks/*";
            upstream = "localhost:${filebotd}";
          }
          {
            route = "";
            upstream = "localhost:${qbittorrent}";
          }
        ];
      };
  };
}
