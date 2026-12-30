#!/usr/bin/env bash
# Run from the repository root with the trusted comparison commit and fresh archives.
set -euo pipefail
if [[ $# != 3 ]]; then
    echo "Usage: $0 BASE_COMMIT CABAL_SDIST STACK_SDIST" >&2
    exit 2
fi
base=$1
locked=(stack --stack-yaml stack-source-checks.yaml --system-ghc --no-install-ghc --lock-file=error-on-write)
snapshot=$("${locked[@]}" path --snapshot-install-root)
guard="$snapshot/bin/python-guard"
if [[ ! -x "$guard" ]]; then
    "${locked[@]}" build --no-copy-bins python-guard
fi
mode=(check . "$base")
# This exact predecessor has no policy. Bind its first baseline to the reviewed index blob.
if [[ "$base" == 9b15772f003152dd312a19eb6c28ae5de64d9719 ]]; then
    git --no-replace-objects cat-file -e "$base^{commit}"
    [[ $(git --no-replace-objects rev-parse --verify :.python-guard.jsonl) == f6983d5f5b20a2373b4ab1c6961e413c9fe36926 ]] || {
        echo "Unexpected initial Python guard baseline" >&2
        exit 1
    }
    mode=(validate .)
fi
exec "$guard" "${mode[@]}" --archive cabal "$2" --archive stack "$3"
