let
  readKey = f: builtins.replaceStrings [ "\n" ] [ "" ] (builtins.readFile f);
in
rec {
  workstations = {
    ssh =
      desk.pd.ssh
      ++ armspan.pd.ssh
      ++ [
        yubis.ssh.ring
        yubis.ssh.cab
      ];
  };

  armspan = {
    age = readKey ./keys/age/armspan.pub;
    host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJH4jY022cUJqrgkhW1lnjbPaF6eqfizeKC9XJgzmWDz";
    pd.age = readKey ./keys/age/pd.armspan.pub;
    pd.ssh = [ "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBLvrXCgikdSPUKxIoYJjiWFAWHW7AAmLZa9WuIXQ4Ub" ];
  };

  desk = {
    age = readKey ./keys/age/desk.pub;
    host = readKey ./keys/ssh/host/desk.mldsa44-ed25519.pub;
    pd.age = readKey ./keys/age/pd.desk.pub;
    pd.ssh = [ "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFWXGORnABVvcG3aIp/l0Y0mK6puJHZndPkd+XeoyV5i" ];
  };

  htpc = {
    age = readKey ./keys/age/htpc.pub;
    host = readKey ./keys/ssh/host/htpc.mldsa44-ed25519.pub;
  };

  pi = {
    age = readKey ./keys/age/pi.pub;
    host = readKey ./keys/ssh/host/pi.mldsa44-ed25519.pub;
  };

  donix = {
    age = readKey ./keys/age/donix.pub;
    host = readKey ./keys/ssh/host/donix.mldsa44-ed25519.pub;
  };

  rpt.host = readKey ./keys/ssh/host/rpt.mldsa44-ed25519.pub;
  wrt.host = readKey ./keys/ssh/host/wrt.mldsa44-ed25519.pub;

  # stuck in the past
  mini.host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIL3CTEUXX86VTMmQ5fD/9hxs3vMSMzZ9+9CZwM5Nmjzf";

  # synology is my worst tech purchase ever
  # > ssh nas ssh -V
  # ** WARNING: connection is not using a post-quantum key exchange algorithm.
  # ** This session may be vulnerable to "store now, decrypt later" attacks.
  # ** The server may need to be upgraded. See https://openssh.com/pq.html
  # OpenSSH_8.2p1, OpenSSL 1.1.1u  30 May 2023
  nas.host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPCr0As2pRGeusU+VocQD8dsY8NMKze6O9Ox9TOjHMfC";

  yubis = {
    # via:
    # ykman piv keys generate --algorithm eccp384 --pin-policy once --touch-policy cached 9a tmp.pem
    ssh = {
      ring = "ecdsa-sha2-nistp384 AAAAE2VjZHNhLXNoYTItbmlzdHAzODQAAAAIbmlzdHAzODQAAABhBBTstzWI0/wOM5YS526QBffV7maOAG+bPum7dXwcFGsmCdDz6pYdznBfAtqB8Id1SElOwQeQzKaCcKHAUm9K1lMjFa11PBI/XRPs/qtUIUtKf+IDAKiOKZtOIWtAlzvE9Q==";
      cab = "ecdsa-sha2-nistp384 AAAAE2VjZHNhLXNoYTItbmlzdHAzODQAAAAIbmlzdHAzODQAAABhBEHYVca71Euv7drUdEKD2D5LHUexlzA+q/j1N20rf+EpI77Bzi99rVOY8duwrYco85aB1Q9S702QIcKSUcDfWtATbbQIcsE3hLtBRT4I899r5XVPwVETwBHnalxlvJEE5g==";
    };

    age = {
      ring = readKey ./keys/age/yubiring.pub;
      cab = readKey ./keys/age/yubicab.pub;
    };
  };
}
