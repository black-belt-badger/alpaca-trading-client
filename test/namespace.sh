#!/bin/sh
set -eu
if test "$1" = --peer; then
    exec python3 -I -B -u "$2" "$1"
fi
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
case "$5" in
    ordinary)
        printf '[req]\ndistinguished_name=dn\n[dn]\n' >conf
        host=paper-api.alpaca.markets
        for ca in bundle unknown; do
            openssl req -config conf -new -x509 -nodes -days 1 -subj "/CN=fixture-$ca" -newkey ec \
                -pkeyopt ec_paramgen_curve:prime256v1 -addext basicConstraints=critical,CA:TRUE -keyout "$ca.key" -out "$ca"
        done
        openssl req -config conf -new -nodes -subj "/CN=$host" -newkey ec \
            -pkeyopt ec_paramgen_curve:prime256v1 -keyout leaf.key -out request
        printf 'subjectAltName=DNS:%s\nextendedKeyUsage=serverAuth\n' "$host" >ext
        openssl x509 -req -in request -CA bundle -CAkey bundle.key -days 1 -set_serial 15 -extfile ext -out leaf
        "$1" ordinary-peer
        test ! -e no-key-log
        ;;
    transport) "$6" "$7" "$1" "$2" ;;
    *) exit 2 ;;
esac
