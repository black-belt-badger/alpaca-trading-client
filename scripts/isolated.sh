#!/bin/bash
# Called by the test suite, from the package root.
set -euo pipefail
binary=$(realpath "$1")
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
locked=(stack --stack-yaml stack-source-checks.yaml --system-ghc --no-install-ghc --lock-file=error-on-write)
"${locked[@]}" build --no-copy-bins interactive-process
"${locked[@]}" exec -- ghc -package interactive-process -package async -Wall -Werror -threaded \
    -outputdir "$tmp" -o "$tmp/supervise-peer" scripts/SupervisePeer.hs
supervisor="$tmp/supervise-peer"
if [[ -n ${PAPER_TEST_KERNEL:-} ]]; then
    env -i PATH=/usr/bin:/bin TMPDIR="$tmp" bash scripts/guest.sh "$binary" "$PAPER_TEST_KERNEL" "$supervisor"
    exit
fi
for phase in ordinary transport; do
    env -i PATH=/usr/bin:/bin unshare -Urnm --propagation private \
        sh test/namespace.sh "$binary" "$(realpath test/peer.py)" "$(readlink /proc/self/ns/net)" "$(readlink /proc/self/ns/mnt)" "$phase" "$supervisor" "$(realpath test/namespace.sh)"
done
