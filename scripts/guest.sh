#!/bin/bash
# Optional Debian x86_64 runner for hosts without unprivileged sockets.
# No disk, network device, shared folders, host certs or host environment.
set -euo pipefail
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
root=$tmp/root
mkdir -p "$root"/{bin,dev,etc/ssl/certs,proc,sys,tmp,usr/lib}
touch "$root"/etc/{hosts,nsswitch.conf,ssl/certs/ca-certificates.crt}
cp "$1" "$root/contracts"
cp "$3" "$root/supervise-peer"
cp test/{namespace.sh,peer.py} "$root/"
cp -L /usr/bin/{busybox,python3,openssl} "$root/bin"
ln -s busybox "$root/bin/sh"
cp -r /usr/lib/python3.13 "$root/usr/lib/"
# The interpreter's prefix must match its standard library.
mkdir "$root/usr/bin"
mv "$root/bin/python3" "$root/usr/bin/"
ldd "$root"/bin/{busybox,openssl} "$root/usr/bin/python3" "$1" "$3" \
    /usr/lib/python3.13/lib-dynload/_{ssl,hashlib}*.so |
    awk '$2=="=>" && $3~/^\// {print $3} $1~/^\/.*ld-linux/ {print $1}' |
    sort -u | xargs cp -L --parents -t "$root"
cat >"$root/init" <<'INIT'
#!/bin/sh
export PATH=/bin:/usr/bin
/bin/busybox --install -s /bin
mount -t proc proc /proc
mount -t sysfs sys /sys
mount -t devtmpfs dev /dev
export OPENSSL_CONF=/dev/null
run_phase() {
    unshare -nm sh /namespace.sh /contracts /peer.py "$(readlink /proc/self/ns/net)" "$(readlink /proc/self/ns/mnt)" "$1" /supervise-peer /namespace.sh
}
if run_phase ordinary && run_phase transport; then echo PEER_SUITE_COMPLETE; fi
poweroff -f
INIT
chmod +x "$root/init"
(cd "$root"; find . -print0 | cpio --null -o -H newc --quiet >"$tmp/initrd")
timeout 420 qemu-system-x86_64 -accel tcg -cpu max -m 1536 -nodefaults -no-reboot \
    -display none -nic none -serial stdio -kernel "$2" -initrd "$tmp/initrd" \
    -append 'console=ttyS0 quiet panic=-1' | tee "$tmp/console"
grep -q '^PEER_SUITE_COMPLETE' "$tmp/console"
