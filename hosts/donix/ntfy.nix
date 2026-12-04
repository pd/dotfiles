{
  config,
  pd,
  ...
}:
let
  port = 2600;
  metricsPort = 9712;
  dataDir = "/var/lib/ntfy-sh";
in
{
  networking.firewall.allowedTCPPorts = [ metricsPort ];

  age.secrets."ntfy-auth.env" = { };

  services.ntfy-sh = {
    enable = true;
    environmentFile = config.age.secrets."ntfy-auth.env".path;
    settings = {
      base-url = "https://ntfy.krh.me";
      listen-http = "localhost:${toString port}";
      behind-proxy = true;
      web-root = "disable";

      cache-file = "${dataDir}/cache-file.db";

      log-format = "json";
      enable-metrics = true;
      metrics-listen-http = "${pd.net.wg.ipv4.donix}:${toString metricsPort}";

      auth-file = "${dataDir}/auth.db";
      enable-login = true;
      enable-signup = false;
      auth-default-access = "deny-all";
      auth-users = [
        "pub:$2a$10$sPS2JlFkGJ2R5yTqL0qvYuwREXFyumiYdeOxDzsrGv9bg9N2sbDwC:user"
        "sub:$2a$10$1t7Bf.4mmCj0Ht5wgz9pXeuTpC9iTKHAXItFW37weT68HdjpGrjSy:user"
      ];
      auth-access = [
        "pub:*:wo"
        "sub:*:ro"
      ];
    };
  };

  systemd.services.ntfy-sh = {
    wants = [ "systemd-networkd-wait-online@wg0.service" ];
    after = [ "systemd-networkd-wait-online@wg0.service" ];
    startLimitIntervalSec = 0;
    serviceConfig = {
      Restart = "on-failure";
      RestartSec = "5s";
    };
  };
}
