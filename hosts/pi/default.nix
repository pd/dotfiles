{ pd, pkgs, ... }:
let
  mini = pd.net.hosts.mini.ssh;
in
{
  imports = [
    ./hardware-configuration.nix
    ../../modules/nameserver
  ];

  system.stateVersion = "26.05";
  time.timeZone = "America/Chicago";
  docs.enable = false;

  networking.hostName = "pi";
  lan.wired.interface = "end0";
  wg.natInterface = "end0";

  boot.loader.grub.enable = false;
  boot.loader.generic-extlinux-compatible.enable = true;

  environment.systemPackages = with pkgs; [
    nmap
    traceroute
  ];

  monitoring.heartbeat = true;
  monitoring.processes = {
    dnsmasq.comm = [ "dnsmasq" ];
  };
}
