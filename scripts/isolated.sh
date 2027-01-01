#!/bin/bash
# Called by the test suite, from the package root.
set -euo pipefail
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
locked=(stack --stack-yaml stack-source-checks.yaml --system-ghc --no-install-ghc --lock-file=error-on-write)

build_supervisor() {
    "${locked[@]}" exec -- ghc -package interactive-process -package async -package unix -Wall -Werror -threaded \
        -outputdir "$tmp" -o "$1" scripts/SupervisePeer.hs
}

if [[ $1 == --build-supervisor ]]; then
    build_supervisor "$2"
    exit
fi

binary=$(realpath "$1")
if [[ -n ${PAPER_TEST_SUPERVISOR:-} ]]; then
    supervisor=$(realpath -e "$PAPER_TEST_SUPERVISOR")
    test -x "$supervisor"
else
    supervisor="$tmp/supervise-peer"
    "${locked[@]}" build --no-copy-bins interactive-process
    build_supervisor "$supervisor"
fi

if [[ -n ${PAPER_TEST_KERNEL:-} ]]; then
    env -i PATH=/usr/bin:/bin TMPDIR="$tmp" bash scripts/guest.sh "$binary" "$PAPER_TEST_KERNEL" "$supervisor"
    exit
fi
for phase in ordinary transport; do
    env -i PATH=/usr/bin:/bin unshare -Urnm --propagation private \
        sh test/namespace.sh "$binary" "$(realpath test/peer.py)" "$(readlink /proc/self/ns/net)" "$(readlink /proc/self/ns/mnt)" "$phase" "$supervisor" "$(realpath test/namespace.sh)"
done
