{ config, ... }:
{
  age.secrets."knot.env".file = ./secrets/knot.env.age;

  services.tangled.knot-rs = {
    enable = true;
    environmentFile = config.age.secrets."knot.env".path;
    openFirewall = true;

    settings = {
      server = {
        hostname = "knot.krh.me";
        admins = [ "did:plc:zlgpmoqcwkk57uzfhzgs22xm" ];
        ssh_listen_addr = "[::]:22";
      };

      xrpc = {
        trusted_proxy_header = "x-forwarded-for";
        trusted_proxies = [
          "127.0.0.1"
          "::1"
        ];
      };

      acl.admission = "closed";
      atproto.plc_directory = "https://plc.directory";
      contact.email = "knot@krh.me";
      git.object_format = "sha1";
      lfs.store_path = "/var/lib/knot/lfs";
      homepage.enabled = false;
    };
  };
}
