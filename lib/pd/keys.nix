let
  # TODO: prolly oughta trim but don't want to pass in lib,
  # and too lazy to look up a way to do it solely with builtins
  readKey = builtins.readFile;
in
rec {
  workstations = {
    ssh = desk.pd.ssh ++ armspan.pd.ssh;
  };

  armspan = {
    age = readKey ./keys/age/armspan.pub;
    host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJH4jY022cUJqrgkhW1lnjbPaF6eqfizeKC9XJgzmWDz";
    pd.age = readKey ./keys/age/pd.armspan.pub;
    pd.ssh = [ "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBLvrXCgikdSPUKxIoYJjiWFAWHW7AAmLZa9WuIXQ4Ub" ];
  };

  desk = {
    age = readKey ./keys/age/desk.pub;
    host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILcEEOBXFz8ou90PBcjGHCTFk7IId7f1yWos4wcMOw4O";
    pd.age = readKey ./keys/age/pd.desk.pub;
    pd.ssh = [ "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFWXGORnABVvcG3aIp/l0Y0mK6puJHZndPkd+XeoyV5i" ];
  };

  htpc = {
    age = readKey ./keys/age/htpc.pub;
    host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILXXIw+W67xspYHKnGzwcRKnQD+kc2LxoOoqqW446peT";
  };

  pi = {
    age = readKey ./keys/age/pi.pub;
    host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIKkt8ZKVXnlhfBG2WhvVotx8mH8T1gq0Wc89UdcnB4Lv";
    root.ssh = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBnU71ehvOaoITSJPp+dlmmiZ21tZov5d1pWk/gjJPKF"
    ];
  };

  donix = {
    age = readKey ./keys/age/donix.pub;
    host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIIdTBpuFgrGnXA734UeS+1eUVB4UwkOqyiRFIzc3hSqh";
  };

  mini.host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIL3CTEUXX86VTMmQ5fD/9hxs3vMSMzZ9+9CZwM5Nmjzf";
  nas.host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIPCr0As2pRGeusU+VocQD8dsY8NMKze6O9Ox9TOjHMfC";
  rpt.host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIHXZ2e71rIHuRQfUSf7JfjNkpo1846fGQXzg6VdbiCUf";
  wrt.host = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICRtsDNp+fMVKf3lBPBOO0XyFDoARVJuHAtz0rkba164";

  yubis = {
    ring = "age1yubikey1qwpnm5gflajwaptyzmhrapandm2flm2x97hlsps9lt3q48zkrnqvcx4qk4g";
    cab = "age1yubikey1q2m5hrmgxhhg6yzdz4y8sstucwlaklrmghl4nx69qrtyknunsd8m6ukcs8q";
  };
}
