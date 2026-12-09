{
  dmerge,
  pd,
  ...
}:
let
  inherit (pd.net) lan;

  forwardRule =
    name:
    {
      ip ? null,
      port,
      family ? "ipv6",
      proto ? [
        "tcp"
        "udp"
      ],
    }:
    {
      inherit name proto family;
      target = "ACCEPT";
      src = "wan";
      dest = "*";
      dest_port = port;
    }
    // (if ip != null then { dest_ip = [ ip ]; } else { });

  dnat =
    name:
    {
      ip,
      port,
      proto ? [
        "tcp"
        "udp"
      ],
    }:
    {
      inherit name proto;
      src = "wan";
      dest = "lan";
      target = "DNAT";
      src_dport = port;
      dest_ip = ip;
      dest_port = port;
    };

  hostSuffix6 = host: "::${toString lan.hosts.${host}.id}/-64";
in
{
  rule = dmerge.append [
    (forwardRule "www6" {
      proto = [ "tcp" ];
      ip = hostSuffix6 "htpc";
      port = 443;
    })

    (forwardRule "knot-ssh6" {
      proto = [ "tcp" ];
      ip = hostSuffix6 "htpc";
      port = 22;
    })

    (forwardRule "wg6" {
      proto = [ "udp" ];
      ip = hostSuffix6 "pi";
      port = 51930;
    })
  ];

  redirect = [
    (dnat "www" {
      proto = [ "tcp" ];
      ip = lan.ipv4.htpc;
      port = 443;
    })

    (dnat "knot-ssh" {
      proto = [ "tcp" ];
      ip = lan.ipv4.htpc;
      port = 22;
    })

    (dnat "qbittorrent" {
      ip = lan.ipv4.htpc;
      port = 51000;
    })

    (dnat "wg" {
      proto = [ "udp" ];
      ip = lan.ipv4.pi;
      port = 51930;
    })
  ];
}
