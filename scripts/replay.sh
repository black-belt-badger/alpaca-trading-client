#!/bin/bash
# Supply the two archives and the independently recorded Client SHA-256.
set -euo pipefail
[[ $# == 3 && $3 =~ ^[0-9a-f]{64}$ ]]
[[ $(awk -F: 'NR>2 {gsub(/ /,"",$1); print $1}' /proc/net/dev) == lo ]]
awk 'NR>1 && $1!="lo" {exit 1}' /proc/net/route
awk '$NF!="lo" {exit 1}' /proc/net/ipv6_route
echo "Build namespace contains only loopback"
export GHC_ENVIRONMENT=-
unset GHC_PACKAGE_PATH CABAL_PROJECT STACK_YAML
unset APCA_API_KEY_ID APCA_API_SECRET_KEY ALPACA_PAPER_KEY_ID ALPACA_PAPER_SECRET_KEY
out=$(mktemp -d "$(realpath -e "${TMPDIR:-/tmp}")/paper.XXXXXXXX")
echo "Replay in $out"
mkdir "$out/tmp"
export TMPDIR="$out/tmp"
source_root=$(realpath -e "$(dirname "$0")/..")
api_archive=$(realpath -e -- "$1")
client_archive=$(realpath -e -- "$2")
cd "$out"
cp "$source_root"/stack-source-checks.yaml{,.lock} .
stack --stack-yaml stack-source-checks.yaml --system-ghc --no-install-ghc \
    --lock-file=error-on-write exec -- ghc -v0 -Wall -Werror -threaded -package source-archive \
    -outputdir "$out/archive-tool-build" -o "$out/stage-source-archive" "$source_root/scripts/StageSourceArchive.hs"
timeout 30 ./stage-source-archive copy "$api_archive" api.tar.gz
timeout 30 ./stage-source-archive copy "$client_archive" client.tar.gz
printf '%s  api.tar.gz\n%s  client.tar.gz\n' \
    f6054a1aacb9462ffc9592e3572ef75ae5f41638ddaa69f787c36f5126f8de8e "$3" >source.sha256
sha256sum -c source.sha256
timeout 30 ./stage-source-archive release api.tar.gz alpaca-trading-api-0.1.0.0 staged-api >api.members
mv -- staged-api/alpaca-trading-api-0.1.0.0 alpaca-trading-api
rmdir -- staged-api
(cd "$source_root" && cabal sdist --ignore-project --builddir="$out/archive-list-build" --list-only --null-sep -o -) |
    timeout 30 ./stage-source-archive source "$source_root" client.tar.gz alpaca-trading-client-0.1.0.0 staged-client >client.members
mv -- staged-client/alpaca-trading-client-0.1.0.0 alpaca-trading-client
rmdir -- staged-client
cd alpaca-trading-client
ghc --version
stack --numeric-version
cabal --version
hpack --version
sha256sum stack.yaml.lock cabal.project.freeze >"$out/locks.sha256"
bash scripts/check-source.sh
for path in . examples/offline-consumer ../alpaca-trading-api; do
    (cd "$path"; cp *.cabal "$out/expected"; hpack --force; cmp *.cabal "$out/expected"; cabal check)
done
# Compile the packaged launcher against the prepared Stack snapshot before
# either test driver runs. The contracts test does not have to build tools.
export PAPER_TEST_SUPERVISOR="$out/supervise-peer"
bash scripts/isolated.sh --build-supervisor "$PAPER_TEST_SUPERVISOR"
locked=(stack --system-ghc --no-install-ghc --lock-file=error-on-write)
docs_stack=("${locked[@]}" --stack-yaml stack-source-checks.yaml)
docs_tools=$("${docs_stack[@]}" path --snapshot-install-root)
docs_checker="$docs_tools/bin/haddock-bundles"
docs_runner=("${docs_stack[@]}" exec -- runghc -package=aeson -package=xml-conduit -package=temporary -Wall -Werror scripts/Documentation.hs)
"${docs_runner[@]}" --coverage-policy > "$out/haddock-coverage.json"
"$docs_checker" --policy "$out/haddock-coverage.json" check-coverage \
    alpaca-trading-client.cabal lib "$3" "$(uname -m)-linux" "ghc-$(ghc --numeric-version)" \
    --flag offline-replay=false --flag paper-stream=false --flag paper-submit=false
"${locked[@]}" path --compiler-exe
"${locked[@]}" ls dependencies --test >"$out/stack-dependencies"
"${locked[@]}" test --ghc-options=-Werror
cabal build all --offline --ghc-options=-Werror
cabal build all --offline --enable-tests --ghc-options=-Werror
cabal test all --offline --enable-tests --ghc-options=-Werror --test-show-details=direct
bash scripts/installed.sh "$out"
"${locked[@]}" haddock --no-haddock-deps
sha256sum -c "$out/locks.sha256"
docs=alpaca-trading-client-0.1.0.0-docs
stackdocs=$("${locked[@]}" path --local-doc-root --haddock --no-haddock-deps)/alpaca-trading-client-0.1.0.0
cp -r "dist/doc/html/$docs" "$out/$docs"
cp -r stack-source-checks.yaml stack-source-checks.yaml.lock LICENSE examples offline stream submit test-submit scripts test test-offline test-stream "$out/$docs/"
"${docs_runner[@]}" "$docs_checker" "$out/$docs" "$stackdocs"
tar --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner -C "$out" -cf - "$docs" |
    gzip -n >"$out/$docs.tar.gz"
mkdir "$out/unpacked"
tar xzf "$out/$docs.tar.gz" -C "$out/unpacked"
diff -r "$out/$docs" "$out/unpacked/$docs"
(cd "$out/unpacked/$docs"; bash scripts/check-source.sh)
cd "$out"
sha256sum -c source.sha256
sha256sum *-docs.tar.gz >docs.sha256
tar tzf *-docs.tar.gz >docs.members
grep 'Alpaca-Trading-Paper.html' docs.members
cat docs.sha256
echo "PASS source archive replay"
