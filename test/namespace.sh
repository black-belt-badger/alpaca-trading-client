#!/bin/sh
set -eu
test "$3" != "$(readlink /proc/self/ns/net)"
test "$4" != "$(readlink /proc/self/ns/mnt)"
ip link set lo up
test "$(awk -F: 'NR>2 {gsub(/ /,"",$1); print $1}' /proc/net/dev)" = lo
awk 'NR>1 && $1!="lo" {exit 1}' /proc/net/route
awk '$NF!="lo" {exit 1}' /proc/net/ipv6_route
echo "Isolated network, only loopback, no external routes"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cd "$tmp"
printf '127.0.0.1 paper-api.alpaca.markets\n' >hosts
echo 'hosts: files' >nsswitch
touch bundle
mount --bind "$tmp/hosts" /etc/hosts
mount --bind "$tmp/nsswitch" /etc/nsswitch.conf
mount --bind "$tmp/bundle" /etc/ssl/certs/ca-certificates.crt
python3 -I -B -u "$2" "$1"
