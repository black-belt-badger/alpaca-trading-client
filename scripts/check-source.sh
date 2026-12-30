#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
locked=(stack --stack-yaml "$root/stack-source-checks.yaml" --system-ghc --no-install-ghc --lock-file=error-on-write)
"${locked[@]}" exec -- runghc -package=archive-inventory -Wall -Werror "$root/scripts/Inventory.hs"

# Check the authored tree without traversing Git metadata or build products.
stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
tar --exclude=.git --exclude=.stack-work --exclude=dist --exclude=dist-newstyle -cf - . | tar -xf - -C "$stage"
snapshot=$("${locked[@]}" path --snapshot-install-root)
"$snapshot/bin/haddock-bundles" check-markdown "$stage"
