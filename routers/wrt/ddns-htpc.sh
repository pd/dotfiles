#!/bin/sh

ubus call dhcp ipv6leases |
  jsonfilter -e '$.device["br-lan"].leases[@.hostname="htpc"]["ipv6-addr"][*].address' |
  grep -v fded: |
  grep ':12$'
