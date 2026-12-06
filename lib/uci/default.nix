{
  dmerge,
  lib,
  pd,

  authorized-keys,
}:
with lib;
{
  bridgeLan =
    n: macaddr:
    let
      devs = map (i: {
        inherit macaddr;
        name = "lan${toString i}";
      }) (range 1 n);
    in
    devs
    ++ [
      {
        name = "br-lan";
        type = "bridge";
        ports = catAttrs "name" devs;
      }
    ];

  wifi = rec {
    bands = {
      "2g" = {
        band = "2g";
        channel = 1;
        htmode = "HE40";
      };
      "5g" = {
        band = "5g";
        channel = 36;
        htmode = "HE80";
      };
    };

    device = path: {
      inherit path;
      type = "mac80211";
      country = "US";
      cell_density = "1";
    };

    iface = device: {
      inherit device;
      network = "lan";
      ssid = pd.net.wifi.ssid;
      encryption = "psk2";
      key._secret = "wifi_password";
    };

    sta = device: (iface device) // { mode = "sta"; };
    ap =
      device:
      (iface device)
      // {
        mode = "ap";
        ieee80211r = true;
        ieee80211w = 1; # PMF optional
        ft_over_ds = false;
        mobility_domain = "dead";
      };

    off = {
      disabled = true;
    };

    wds = {
      wds = true;
    };
  };

  mkRouter =
    hostname: secrets: custom:
    { pkgs, ... }:
    let
      host = pd.net.hosts.${hostname};
      acmeCert = "/etc/ssl/acme/*.home.krh.me";
    in
    dmerge.merge {
      deploy = {
        host = "${hostname}.home";
        sshConfig.Port = 1222;
        sshConfig.HostKeyAlias = hostname;
        sshConfig.ServerAliveInterval = 5;
        sshConfig.ServerAliveCountMax = 3;
      };

      secretsCommand = pkgs.writeShellScript "${hostname}-secrets" ''
        exec ${pkgs.age}/bin/age -d -i "$HOME/.config/age/key" ${secrets}
      '';
      users.root.hashedPasswordSecret = "root_password";

      etc."dropbear/authorized_keys".text = concatStringsSep "\n" authorized-keys;
      etc."ssh/sshd_config.d/${hostname}.conf".text = ''
        Port 22
        Port 1222
        PasswordAuthentication no
        AuthorizedKeysFile /etc/dropbear/authorized_keys
      '';

      uci.settings = {
        acme = {
          acme.main.account_email = "letsencrypt@krh.me";
          cert.home = {
            domains = [ "*.home.krh.me" ];
            validation_method = "dns";
            dns = "dns_dgon";
            credentials = [ { _secret = "acme_do_api_key"; } ];
          };
        };

        uhttpd.uhttpd.main = {
          listen_http = [ "${host.lan.ipv4}:80" ];
          listen_https = [
            "${host.lan.ipv4}:443"
            "[${host.lan.ipv6}]:443"
          ];

          # written by acme, then linked here via hotplug. see below
          cert = "/etc/uhttpd.crt";
          key = "/etc/uhttpd.key";

          # handle redirects ourselves
          redirect_https = false;
          interpreter = [ ".redirect=/bin/sh" ];
          index_page = [ "index.redirect" ];

          home = "/www";
          cgi_prefix = "/cgi-bin";
          lua_prefix = [
            "/cgi-bin/luci=/usr/lib/lua/luci/sgi/uhttpd.lua"
          ];
          ubus_prefix = "/ubus";

          rfc1918_filter = true;
          no_dirlists = true;
        };

        dropbear.dropbear = [
          {
            DirectInterface = "lan";
            Port = 1222;
            PasswordAuth = "off";
          }
        ];

        system = {
          system = [
            {
              inherit hostname;
              zonename = "America/Chicago";
            }
          ];

          timeserver.ntp = {
            enabled = true;
            enable_server = false;
            server = [
              "0.openwrt.pool.ntp.org"
              "1.openwrt.pool.ntp.org"
              "2.openwrt.pool.ntp.org"
              "3.openwrt.pool.ntp.org"
            ];
          };
        };

        network = {
          interface.loopback = {
            device = "lo";
            proto = "static";
            ipaddr = "127.0.0.1";
            netmask = "255.0.0.0";
          };

          interface.lan = {
            device = "br-lan";
            proto = "static";
            netmask = pd.net.lan.netmask;
            dns = pd.net.resolvers pd.net.lan;
            dns_search = [ "home" ];
          };
        };

        firewall = {
          defaults = [
            {
              input = "REJECT";
              output = "ACCEPT";
              forward = "REJECT";
              synflood_protect = true;
            }
          ];

          zone = [
            {
              name = "lan";
              input = "ACCEPT";
              output = "ACCEPT";
              forward = "ACCEPT";
              network = [ "lan" ];
              log = false;
            }

            {
              name = "wan";
              input = "REJECT";
              output = "ACCEPT";
              forward = "REJECT";
              network = [
                "wan"
                "wan6"
              ];
              masq = true;
              mtu_fix = true;
              log = false;
            }
          ];

          forwarding.lan_wan = {
            src = "lan";
            dest = "wan";
          };

          rule = import ./default-firewall-rules.nix;
        };

        prometheus-node-exporter-lua = {
          prometheus-node-exporter-lua.main = {
            listen_interface = "lan";
            listen_ipv6 = true;
            listen_port = 9100;
          };
        };

        usteer.usteer = [
          {
            network = "lan";
            signal_diff_threshold = 8;
            roam_scan_snr = "-65";
          }
        ];
      };

      packages = [
        "acme-acmesh"
        "acme-acmesh-dnsapi"
        "coreutils-stty"
        "drill"
        "iperf3"
        "luci"
        "luci-app-usteer"
        "luci-ssl"
        "openssh-server"
        "owut"
        "prometheus-node-exporter-lua-netstat"
        "prometheus-node-exporter-lua-openwrt"
        "prometheus-node-exporter-lua-wifi"
        "prometheus-node-exporter-lua-wifi_stations"
        "tcpdump"
        "wpad"
        "zsh"
      ];

      etc."sysupgrade.conf".text = ''
        ## This file contains files and directories that should
        ## be preserved during an upgrade.
        /www/index.redirect
        /etc/ssh
      '';

      # overwrite any self-signed cert uhttpd generated
      etc."hotplug.d/acme/50-uhttpd".text = ''
        case "$ACTION" in
        issued | renewed)
          ln -sf '${acmeCert}.fullchain.crt' /etc/uhttpd.crt
          ln -sf '${acmeCert}.key' /etc/uhttpd.key
          /etc/init.d/uhttpd reload
          ;;
        esac
      '';

      # TODO: Should not really be reaching into deploySteps at all,
      # it's explicitly marked internal. still doing it.

      # Install just enough for a decent zsh env that works via tramp + ghostty
      deploySteps.zsh = {
        priority = 100;
        copy = "";
        apply = ''
          cat >/root/.profile <<EOF
          if [[ "\$TERM" == "dumb" ]]; then
            export PS1='$ '
          elif which zsh >/dev/null 2>&1; then
            exec zsh -il
          fi
          EOF

          cat >/root/.zshrc <<'EOF'
          export PROMPT='%n@%m:%~/ > '

          if [[ "''${INSIDE_EMACS:-}" == ghostel* || "$TERM" = "xterm-ghostty" ]]; then
            source /root/.ghostel.zsh
          fi
          EOF
        '';
      };

      deploySteps.ghostel = {
        priority = 96;
        copy = ''
          scp ${pkgs.unstable.emacsPackages.ghostel.src}/etc/shell/ghostel.zsh device:/tmp/ghostel.zsh
        '';
        apply = ''
          cp /tmp/ghostel.zsh /root/.ghostel.zsh
          chmod 0644 /root/.ghostel.zsh
        '';
      };

      deploySteps.terminfo =
        let
          # pkgs.ghostty is linux only, so gank terminfo from there if
          # we're running on darwin
          ghostty =
            if pkgs.stdenv.hostPlatform.isLinux then
              pkgs.ghostty
            else
              (import pkgs.path { system = "x86_64-linux"; }).ghostty;
        in
        {
          priority = 95;
          copy = ''
            scp ${ghostty.terminfo}/share/terminfo/x/xterm-ghostty device:/tmp/xterm-ghostty.ti
          '';
          apply = ''
            mkdir -p /usr/share/terminfo/x
            cp /tmp/xterm-ghostty.ti /usr/share/terminfo/x/xterm-ghostty
            chmod 0644 /usr/share/terminfo/x/xterm-ghostty
          '';
        };

      # uhttpd doesn't expose much control over redirects. this absurdity
      # ensures that requests to the IPv4/v6 addresses still respond over
      # HTTP, just in case, but everything else 308s to the HTTPS host
      deploySteps.uhttpdIndex =
        let
          canonical = "${hostname}.home.krh.me";
          index = pkgs.writeText "index.redirect" ''
            case "$HTTPS:$HTTP_HOST" in
            on:${canonical} | on:${canonical}:443 | *:${host.lan.ipv4} | *:${host.lan.ipv4}:* | *:\[${host.lan.ipv6}\]*)
              printf 'Status: 302 Found\r\nLocation: /cgi-bin/luci/\r\n\r\n'
              ;;
            *)
              printf 'Status: 308 Permanent Redirect\r\nLocation: https://${canonical}/cgi-bin/luci/\r\n\r\n'
              ;;
            esac
          '';
        in
        {
          priority = 95;
          copy = ''
            scp ${index} device:/tmp/index.redirect
          '';
          apply = ''
            mv /tmp/index.redirect /www/index.redirect
            chmod 0644 /www/index.redirect
          '';
        };

    } custom;
}
