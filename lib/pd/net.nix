# home:    192.168.40.0/22 fded:40::/48
# wg:      192.168.60.0/24 fded:60::/48
# unknown:        .42.0/24
#
# computers:
#   wrt:        .1, gw
#   rpt:        .2
#   desk:       .10
#   span:       .11
#   htpc:       .12
#   pi:         .13, wg
#   air:        .14
#   win:        .15
#   armspan:    .16
#   mini:       .20
#   prot:       .30
#
# mobile:
#   pd:         .50
#   erin:       .51
#   ipad:       .52
#   avp:        .53
#
# extra interfaces:
#   desk-wifi:  .80
#   htpc-wifi:  .82
#   win-wifi:   .85
#
# appliances:
#   nas:        .100
#   tv:         .101
#   hthub:      .102
#   do:         .110
#
{ lib }:
with lib;
let
  mkIf =
    k: on: custom: defaults:
    if on then { ${k} = defaults // custom; } else { };

  mkLan =
    id: lan: v6:
    mkIf "lan" (lan != false) { } (
      {
        ipv4 = "192.168.40.${toString id}";
      }
      // (if v6 then { ipv6 = "fded:40::${toString id}"; } else { })
    );

  mkWg =
    id: wg:
    mkIf "wg" (wg ? publicKey) wg {
      ipv4 = "192.168.60.${toString id}";
      ipv6 = "fded:60::${toString id}";
    };

  mkSsh =
    hostname: ssh:
    mkIf "ssh" (ssh != false) ssh {
      hostname = "${hostname}.home";
      port = 1222;
    };

  mkHost =
    hostname:
    {
      id,
      v6 ? true,
      duid ? null,
      lan ? { },
      macs ? { },
      ssh ? { },
      wg ? { },
      cnames ? [ ],
    }:
    {
      inherit
        id
        duid
        macs
        cnames
        v6
        ;
    }
    // (mkLan id lan v6)
    // (mkWg id wg)
    // (mkSsh hostname ssh);
in
rec {
  resolvers =
    network: with network; [
      ipv6.pi
      ipv4.pi
      ipv6.htpc
      ipv4.htpc
    ];

  resolvers6 =
    network: with network; [
      ipv6.pi
      ipv6.htpc
    ];

  wifi = {
    ssid = "bazqux";
  };

  lan = {
    cidr = "192.168.40.0/22";
    cidr6 = "fded:40::/64";
    netmask = "255.255.252.0";
    hosts = filterAttrs (_: h: h ? lan) hosts;
    ipv4 = mapAttrs (_: v: v.lan.ipv4) lan.hosts;
    ipv6 = mapAttrs (_: v: v.lan.ipv6) (filterAttrs (_: h: h.v6) lan.hosts);
  };

  wg = {
    cidr = "192.168.60.0/24";
    cidr6 = "fded:60::/64";
    netmask = "255.255.255.0";
    hosts = filterAttrs (_: h: h ? wg) hosts;
    ipv4 = mapAttrs (_: v: v.wg.ipv4) wg.hosts;
    ipv6 = mapAttrs (_: v: v.wg.ipv6) wg.hosts;
    pks = mapAttrs (_: v: v.wg.publicKey) wg.hosts;
  };

  ssh.hosts = filterAttrs (_: h: h ? ssh) hosts;

  hosts = mapAttrs mkHost {
    wrt = {
      id = 1;
      ssh.user = "root";
      cnames = [ "gw" ];
      macs = {
        wan = "94:83:c4:a3:31:20";
        lan = "94:83:c4:a3:31:22";
        radio0 = "94:83:c4:a3:31:23";
        radio1 = "94:83:c4:a3:31:24";
      };
    };

    rpt = {
      id = 2;
      duid = "000300019483c4a4aad2";
      macs = {
        lan = "94:83:c4:a4:aa:d2";
        radio1-ap = "94:83:c4:a4:aa:d6";
        radio1-sta = "96:83:c4:a4:aa:d6";
      };
      ssh.user = "root";
    };

    desk = {
      id = 10;
      duid = "00020000ab1128098d9beaf51da5";
      macs.eth = "2c:f0:5d:db:8d:f3";
    };

    desk-wifi = {
      id = 80;
      duid = "0002deadc0decafe"; # overridden in systemd-networkd config
      macs.wifi = "14:cc:20:23:ea:fc";
    };

    # rip span .11

    htpc = {
      id = 12;
      duid = "00020000ab11c0d46c058a8aa1e2";
      macs.eth = "1c:69:7a:a2:40:de";
      wg.publicKey = "6XlXtEWHKGLySPIPQfvUZK2PWl1Ebdny/4Nrr+K3PAY=";
      cnames = [
        "alerts"
        "budget"
        "grafana"
        "img"
        "jellyfin"
        "koito"
        "lidarr"
        "nix"
        "ns2"
        "prom"
        "prowlarr"
        "radarr"
        "scrobbler"
        "seerr"
        "sonarr"
        "store"
        "torrent"
      ];
    };

    htpc-wifi = {
      id = 82;
      duid = "0002deadc0decafe0082";
      macs.wifi = "b0:a4:60:17:89:87";
    };

    pi = {
      id = 13;
      duid = "00020000ab117bab113ac86ee6d1";
      macs.eth = "d8:3a:dd:70:a7:f5";
      wg.publicKey = "gxwex2QnzByE6+T3h+11D5czdJ2AD6N0M9JVCoYC5iM=";
      cnames = [
        "ns"
        "ns1"
        "wg"
      ];
    };

    air = {
      id = 14;
      duid = "000100012c2b9b1910b58855b7af";
      macs.wifi = "10:b5:88:55:b7:af";
      ssh = false;
    };

    win = {
      id = 15;
      duid = "00010001282008632cf05ddb8d13";
      macs.eth = "2c:f0:5d:db:8d:13";
      ssh = false;
    };

    win-wifi = {
      id = 85;
      duid = "00010001282008632cf05ddb8d13";
      macs.wifi = "14:cc:20:23:ea:6c";
      ssh = false;
    };

    armspan = {
      id = 16;
      duid = "00030001c6d386c13de0";
      macs.wifi = "c6:d3:86:c1:3d:e0";
      ssh.port = 22;
      wg.publicKey = "RIjs/78yl/bH+psjWl+CPJw3+r1l2Nu37YqpiQOt+kk=";
    };

    mini = {
      id = 20;
      duid = "00010001328cc4d51cf64c5afab2";
      macs.eth = "1c:f6:4c:5a:fa:b2";
      ssh.port = 22;
    };

    prot = {
      id = 30;
      duid = "00030001363905df7ff8";
      macs.wifi = "36:39:05:df:7f:f8"; # private, but fixed
      ssh = false;
    };

    pdroid = {
      id = 50;
      macs.wifi = "d4:3a:2c:55:0a:dd";
      ssh = false;
      wg.publicKey = "AZAZ8/p3gO+xiQscHz4p1neYxSUJ7xAq6+wd9kXwwhk=";
    };

    erphone = {
      id = 51;
      duid = "0001000129ad30d098502e23cf69";
      macs.wifi = "98:50:2e:23:cf:69";
      ssh = false;
    };

    erpad = {
      id = 52;
      duid = "000100012228a0c0f0766f681fad";
      macs.wifi = "f0:76:6f:68:1f:ad";
      ssh = false;
    };

    avp = {
      id = 53;
      macs.wifi = "ee:47:b2:66:96:8e";
      ssh = false;
    };

    nas = {
      id = 100;
      duid = "000300019009d05929cc";
      macs.eth = "90:09:d0:59:29:cc";

      # synology ipv6 impl is just hosed, it never picks up the ULA no
      # matter what I do, and if I instead assign it manually nothing
      # is routable.
      v6 = false;

      # DSM has ancient openssh with no PQ KEX
      ssh.kex = "ecdh-sha2-nistp384";
    };

    tv = {
      id = 101;
      macs.eth = "64:95:6c:fe:f0:cd";
      ssh = false;
    };

    hthub = {
      id = 102;
      macs.eth = "cc:ba:bd:43:ef:1b";
      ssh = false;
    };

    donix = {
      id = 110;
      lan = false;
      ssh.hostname = "donix.krh.me";
      wg.publicKey = "kZOU5/Gmj077hLWsDTWOVRBpgY/dxaZ4NxlHv/naxDw=";
      cnames = [ "gatus" ];
    };
  };
}
