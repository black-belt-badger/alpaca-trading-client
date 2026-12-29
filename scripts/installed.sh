#!/bin/bash
# Called from the archive build. Install into a new database with only
# compiler units and the external dependencies in the tested plan.
set -euo pipefail
out=$1
db=$out/db
prefix=$out/installed
ghc-pkg init "$db"
cp dist-newstyle/cache/plan.json "$out/plan.json"
cabal path --output-format=json >"$out/paths.json"
python3 - "$out" <<'PY'
from pathlib import Path
import json, shutil, sys
out = Path(sys.argv[1])
store = Path(json.loads((out/'paths.json').read_text())['compiler']['store-path'])
units = json.loads((out/'plan.json').read_text())['install-plan']
local = {}
for unit in units:
    name = unit['pkg-name']
    if name.startswith('alpaca-'):
        assert unit['style'] == 'local' and unit['pkg-version'] == '0.1.0.0'
        assert Path(unit['pkg-src']['path']).resolve() == out/name
        if unit['component-name'] == 'lib':
            local[name] = unit
assert local['alpaca-trading-api']['id'] in local['alpaca-trading-client']['depends']
# Exclude unrelated components in the solver plan (including executable
# build tools, which have no library registration).
by_id = {unit['id']: unit for unit in units}
needed = {dep for lib in local.values() for dep in lib['depends']}
seen = set()
while needed:
    key = needed.pop()
    unit = by_id[key]
    if key in seen or unit['type'] == 'pre-existing' or unit.get('style') == 'local':
        continue
    seen.add(key)
    shutil.copy(store/'package.db'/(key+'.conf'), out/'db')
    needed.update(unit.get('depends', []))
PY
pkg=(ghc-pkg --no-user-package-db --package-db="$db")
"${pkg[@]}" recache
printf 'import Distribution.Simple\nmain = defaultMain\n' >"$out/Setup.hs"
setup=(runghc -no-user-package-db "$out/Setup.hs")
opts=(--package-db=clear --package-db=global --package-db="$db" --prefix="$prefix" --ghc-options=-Werror)
for name in alpaca-trading-api alpaca-trading-client; do
    cd "$out/$name"
    "${setup[@]}" configure "${opts[@]}"
    "${setup[@]}" build
    # Install the API interface before documenting Client so both public
    # API types link correctly without building docs for the whole store.
    if [[ $name == alpaca-trading-api ]]; then
        "${setup[@]}" haddock
    else
        "${setup[@]}" haddock --for-hackage
    fi
    "${setup[@]}" copy
    "${setup[@]}" register
    unit=$("${pkg[@]}" field "$name" id --simple-output)
    "${pkg[@]}" describe "$name" >"$out/$name.conf"
    grep -Fq "$prefix/lib" "$out/$name.conf"
    opts+=("--dependency=$name=$unit")
done
"${pkg[@]}" check
api=$("${pkg[@]}" field alpaca-trading-api id --simple-output)
grep -Fq "$api" "$out/alpaca-trading-client.conf"
cp -R examples/offline-consumer "$out/caller"
cd "$out/caller"
"${setup[@]}" configure "${opts[@]}"
"${setup[@]}" build
"${setup[@]}" copy
mkdir "$out/empty"
cd "$out/empty"
"$prefix/bin/offline-consumer" | tee "$out/replay.txt"
sha256sum "$out/replay.txt"

compiler=(ghc -fno-code -fforce-recomp -i -no-user-package-db -package-db "$db" -hide-all-packages
          -package base -package bytestring -package text -package-id "$api" -package-id "$unit")
probe() {
    local name=$1 body=$2 pattern=$3
    printf '%s\n' 'module Probe where' 'import Alpaca.Trading.Paper' 'import Alpaca.Trading.Read' "$body" >Probe.hs
    if "${compiler[@]}" Probe.hs >"$out/$name.log" 2>&1; then
        echo "unexpectedly compiled $name"; exit 1
    fi
    grep -Ei "$pattern" "$out/$name.log"
}
probe private 'import Alpaca.Trading.Paper.Engine' 'hidden module'
probe internal 'import Alpaca.Trading.Internal' 'hidden module'
probe framing 'import Alpaca.Trading.Paper.Response' 'hidden module'
probe dispatch 'import Alpaca.Trading.Paper.Dispatch' 'hidden module'
probe forged 'x = Get undefined [] undefined' 'not in scope'
probe coercion 'import Data.Coerce
x :: TradingRead Bool -> TradingRead Int
x = coerce' "Couldn't match"
probe constructor 'x = Credentials undefined undefined' 'not in scope'
probe secret 'x = secret (undefined :: PaperCredentials)' 'not in scope'
probe printable 'x = show (undefined :: PaperCredentials)' 'No instance'
for forbidden in sendRequest submitOrder setManager setOrigin setHeaders setMethod setProxy setTrust execute; do
    probe "$forbidden" "x = $forbidden" 'not in scope'
done
echo "PASS installed public surface and negative compile probes"
