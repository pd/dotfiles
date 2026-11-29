{ ... }:
{
  imports = [
    ./scrape-configs.nix
  ];

  services.prometheus = {
    enable = true;
    enableReload = true;
    webExternalUrl = "https://prom.home.krh.me";
    port = 9999;

    extraFlags = [
      "--web.enable-admin-api"
    ];

    retentionTime = "365d";
    ruleFiles = [ ./prometheus.rules.yaml ];
  };
}
