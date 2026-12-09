{
  dmerge,
  lib,
  pd,
  uci,
  ...
}:
uci.mkRouter "wrt" ./secrets.json.age {
  uci.retain = [
    "luci"
    "rpcd"
    "ubootenv"
  ];

  packages = dmerge.append [
    "ddns-scripts-digitalocean"
    "iwinfo"
    "luci-app-ddns"
    "luci-app-upnp"
  ];

  uci.settings = {
    dhcp = import ./uci.dhcp.nix { inherit lib pd; };
    ddns = import ./uci.ddns.nix { inherit lib; };
    firewall = import ./uci.firewall.nix { inherit dmerge pd; };
    network = import ./uci.network.nix { inherit pd uci; };
    upnpd = import ./uci.upnpd.nix { inherit pd; };
    wireless = import ./uci.wireless.nix { inherit uci; };
  };

  # TODO: should not be touching deploySteps
  deploySteps.ddns =
    let
      scripts = [
        ./ddns-pi.sh
        ./ddns-htpc.sh
      ];
      path = p: "/usr/lib/ddns/${builtins.baseNameOf p}";
    in
    {
      priority = 100;
      copy = lib.concatMapStrings (s: "scp ${s} device:${path s}\n") scripts;
      apply = lib.concatMapStrings (s: ''
        chown root:root ${path s}
        chmod 544 ${path s}
      '') scripts;
    };
}
