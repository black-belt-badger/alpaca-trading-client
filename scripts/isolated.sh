#!/bin/bash
# Called by the test suite, from the package root.
set -euo pipefail
binary=$(realpath "$1")
if [[ -n ${PAPER_TEST_KERNEL:-} ]]; then
    exec env -i PATH=/usr/bin:/bin bash scripts/guest.sh "$binary" "$PAPER_TEST_KERNEL"
fi
for phase in ordinary transport; do
    env -i PATH=/usr/bin:/bin unshare -Urnm --propagation private \
        sh test/namespace.sh "$binary" "$(realpath test/peer.py)" "$(readlink /proc/self/ns/net)" "$(readlink /proc/self/ns/mnt)" "$phase"
done
