# Calling the paper Client

Use GHC 9.10.3 with a threaded runtime on Linux and a system-managed PEM
bundle at `/etc/ssl/certs/ca-certificates.crt`. Missing or empty trust fails
closed. Keep the system clock, resolver and trust store under trusted control.

Import Alpaca.Trading.Paper and Alpaca.Trading.Read. The
[offline consumer](examples/offline-consumer/app/Main.hs) includes a
typechecked `snapshot` function. Its main only constructs reads and replays
synthetic projections. It neither requests secrets nor executes that function.

1. Construct a read with the pure API. Resolve any `Left Validation` before
   handling secrets. For Assets and Positions supply a raw identifier or pair.
   Never pre-escape. For Orders use an order UUID or a separate opaque client
   reference. Validate returned identifiers again before any later lookup.
2. In a separately authorized application, supply a dedicated paper key ID
   and secret directly to `paperCredentials` as strict bytes. Missing values
   must stop the caller. Empty values, whitespace, controls and bytes outside
   visible ASCII fail locally. Syntax cannot prove paper ownership. Never put
   keys in program arguments, logs, traces, failure reports or source. No
   memory wiping is promised.
3. `readPaper credentials request` returns `IO (Either PaperError (Outcome a))`.
   Inspect both layers. Stop on any local error or HTTP failure. Only
   `Right (Success rates value)` carries a projection. Inspect remaining quota
   before another independent decision. Stop at zero or on 429. Missing,
   conflicting or malformed hints do not authorize a retry. The reset epoch
   and per-minute counts are hints only. Protect targets, account information,
   amounts, identifiers and projections even though rendering the outcome
   omits data.

The public operation is polymorphic in the result of the read. For example,
the caller imports `account` and `Account` from `Alpaca.Trading.Account`,
`Outcome` from `Alpaca.Trading.Read` and the Client types and operation
from `Alpaca.Trading.Paper`.

```haskell
snapshot :: PaperCredentials -> IO (Either PaperError (Outcome Account))
snapshot credentials = readPaper credentials account
```

| API module | Builders | Projection |
| --- | --- | --- |
| Account | account | Account |
| Clock | clock | US Clock |
| Assets | assets, asset | list of Asset, Asset |
| Positions | positions, position | open Position list, Position |
| Orders | orders, order, orderByClientId | one Order page, Order, Order |

Start filters with `noAssetFilters` or `noOrderFilters`. Omission leaves
provider defaults intact (typically US equities and both asset statuses,
or open orders, descending, 50). Limit is 1 through 500. Use either time
bounds or one ID cursor. Each list filter occupies one CSV field. Slash
pairs are path inputs, order symbol filters use compact spelling. Decimal
text preserves scale. Treat unknown tokens as inbound only and distinguish
omitted, null and present fields. Sparse orders and one level of legs
do not establish an order's current state. Never assume permissions from a
projection. The pure API defines validation, projection and status semantics.
The Demo maintainer verified all nine read operations against a paper
account on 29 December 2026 using selected inputs. These Client checks use
synthetic data. Pair lookups on positions and other selections outside that
check remain unverified. Account permissions and market conditions vary.
This package provides a paper-only library.

## Transport limits

The client checks the complete unsigned prefix and rebuilds filters for
comparison. It calls the TLS library directly so the validated bytes go to
a single socket without an HTTP manager or further URL processing.
It sends exactly the API escaping with two authentication
headers. A fresh TCP connection to the first resolved address of
`paper-api.alpaca.markets` port 443 uses TLS 1.2 or 1.3, SNI and default
certificate and hostname validation. No proxy, key log, redirects, cookies,
sessions shared across calls or pool. A failed operation may have reached
the server. No automatic replay. Asynchronous cancellation propagates.

The single 30-second budget covers preparation, handshake, exchange and
decoding. A blocked system resolver lookup can finish after cancellation
without sending a request. The socket closes on exit without waiting for
a peer shutdown. Identity only, up to 32 MiB for a 200 entity. The narrow
HTTP/1 parser accepts length, plain chunked framing without extensions,
or authenticated TLS close. For length and chunked responses it rejects
surplus application bytes in the current record or already queued at the
end of the frame. It finishes any started TLS record within the same
deadline, including a fragmented close alert. Between records it stops
as soon as the socket is idle, without waiting for peer closure.
It bounds lines at 8192 bytes and headers at
65536 bytes and 100 nonempty lines across status blocks and trailers.
Informational responses precede the final response. Upgrade is refused.
Other statuses return the API classification immediately after headers,
without parsing their entities. Local failures retain a known final status.
Invalid JSON or projection on 200 gives MalformedSuccess.

## Synthetic order-update replay

Enable the manual `offline-replay` Cabal flag when building together with
the candidate API sibling. The `Alpaca.Trading.Paper.Offline` module runs
invented trade updates and read-only reconciliation on a scripted clock.
The scenario recovers two final REST-confirmed views through a disconnect.
Both runs reach the same exact views, while one lacks an execution seen in
the other. The execution cache is advisory and has a fixed retention limit.

Call `recoverOrder` in a Linux namespace with only loopback enabled. The
scripted peer disconnects after one partial fill. The Client reconnects,
subscribes again and reads the order a second time. The returned `Recovery`
keeps the observed execution quantity separate from the cumulative REST
quantity. Both sockets use local ephemeral ports and invented inputs.

The companion Demo's combined build script runs the finite matrix and an
isolated loopback peer. The managed driver joins its synthetic workers on
stop. The loopback peer uses one reader per epoch, checks full requests
and reconnects on EOF. REST results use the existing one-shot response engine. The offline module uses no account
credentials. The flag defaults to disabled for builds against the
published API archive.

## Install from source archives

This independent project is not affiliated with or endorsed by Alpaca.
See the [MIT license](LICENSE) for original project material. Use verified
0.1.0.0 source archives supplied together, with the prepared caches and
tool versions below. This procedure uses local archives. In a fresh directory
inside a loopback-only environment without credentials, set ARCHIVES to
the absolute archive directory. Check all SHA-256 values against a trusted
manifest before unpacking. Use one offline-consumer at a time.

```sh
set -eu
for pkg in alpaca-trading-api alpaca-trading-client; do
    mkdir "$pkg"
    tar -xzf "$ARCHIVES/$pkg-0.1.0.0.tar.gz" -C "$pkg" --strip-components=1
done
cp -R alpaca-trading-client/examples/offline-consumer caller
echo 'packages: alpaca-trading-api alpaca-trading-client caller' > cabal.project
cp alpaca-trading-client/cabal.project.freeze .
cabal build --offline all
cabal run --offline exe:offline-consumer
```

For your own application, replace caller with your package directory
in cabal.project. In its component, add `alpaca-trading-api >= 0.1.0.0 && < 0.2` and
`alpaca-trading-client >= 0.1.0.0 && < 0.2` to
build-depends. Link with `-threaded`. See alpaca-trading-demo for an offline walkthrough.
Keep the caller's own LICENSE when copying or packaging it separately.
Raw Haddock builds are local inspection output. They can include build
paths, third-party scripts, styles and remote resource references. Review
and stage documentation separately before sharing.

## Observe one paper order

The manual `paper-stream` flag exposes `Alpaca.Trading.Paper.Stream`.
Use the sibling Trading API at commit
`edd6887a5afb33016678713372e2be4d5bf21612` or compatible source.
The Hackage 0.1.0.0 API lacks the stream decoder. The default build
and the nine one-shot reads are unchanged.

`watchPaperOrder credentials orderUUID callback` is network-capable.
It connects only to `wss://paper-api.alpaca.markets/stream` using the
same CA bundle and paper credentials as HTTPS. It requires authorization,
an upgrade response header of at most 16 KiB and an acknowledgement for exactly `trade_updates`. The callback receives
advancing cumulative snapshots of that order from binary or text JSON.
A complete snapshot is usable even when the execution ID is absent.
Return `Continue` to wait or `Stop` to finish with `Stopped`. Equal
duplicates and older snapshots are ignored. Invalid JSON, reserved opcodes
or bits, server masking, invalid continuation sequences, malformed close
text and frames or messages above 64 KiB stop the observation without a
recovery request. Conflicting snapshots can also leave the order uncertain.
This bounded observer relies on the WebSocket library for protocol handling.
It does not claim exhaustive validation of every wire encoding.

On a lost connection, idle timeout or close code 1000, 1001, 1011,
1012, 1013 or 1014 the observer closes the socket,
waits 250 ms and attempts one new subscription. Only after acknowledgement
does it request one fresh order by ID. The observation then ends.
`RecoveredSnapshotOnly` reports a matching, non-regressing REST snapshot.
It cannot reconstruct missing fills. A failed, stale, malformed or
mismatched read leaves the order uncertain. Recovery also rejects duplicate
JSON fields, nesting beyond 16 levels and bodies over 64 KiB before the
usual projection. These extra limits apply only to recovery. An unconfirmed subscription
also stops the run. There is no order submission or cancellation request.

Allow 90 seconds per connection including callbacks, up to 30 seconds per
receive and one 30-second recovery read within that budget. If the first
connection deadline interrupts a subscribed receive, the same single
recovery attempt applies. A deadline during a callback or handshake
ends the run without reconnecting. Caller thread
cancellation propagates. Synchronous callback exceptions terminate the
observer as a connection failure. Keep callbacks short. This is a bounded
observation, with no historical backfill or continuous service guarantee.

Only isolated synthetic TLS tests have exercised this path. With cached
dependencies and the matching sibling, run the following from the Client.
The test creates a private Linux namespace and a disposable trust store.

```sh
unshare -Urn cabal test --offline -fpaper-stream test:paper-stream-tls
```

## Reproduce offline

Use alpaca-trading-api 0.1.0.0. Its Cabal source archive SHA-256
is `f6054a1aacb9462ffc9592e3572ef75ae5f41638ddaa69f787c36f5126f8de8e`.
Extract the verified package in a fresh sibling named alpaca-trading-api.
Use Stack 3.11.1, LTS 24.67 with the checked lock, Hpack 0.39.6 and
cabal-install 3.16.1.0 with the project freeze. Prepare those dependency
caches separately. Use only a clean offline environment. The two solvers
have separate locks. The runtime TLS dependency in both is 2.6.5.
Regenerate the two Cabal manifests from their package.yaml files with
`hpack --force` in each directory and compare before building.
Run `cabal sdist --ignore-project --output-directory="$OUT"` from each clean package,
using an absolute output directory outside both trees. Record both hashes
with `sha256sum`. Keep the build logs local.

The test suite requires Linux user, mount and network namespaces,
util-linux, iproute2, Python 3, OpenSSL and bash. It creates private
mounts for files-only resolution and synthetic trust. The Haskell peer checks
ordinary requests and responses. A second namespace runs the Python peer
for transport, certificate, timeout and cancellation cases. On a restricted
host with no socket access, set PAPER_TEST_KERNEL to an absolute path
to a readable Debian amd64 kernel with built-in initramfs, serial and
namespace support. This uses QEMU x86_64 TCG without a network adapter,
BusyBox, cpio and Debian Python 3.13 to run the same suite inside a
pair of fresh guest namespaces. Neither path changes host networking or trust.

The Python guard checks the Git index and the Cabal and Stack source distributions
against the reviewed policy in the repository root. The remaining peer is
`test/peer.py`. Each manifest names it explicitly. Both launch paths pass it
to `test/namespace.sh`, which starts the interpreter. The guest also copies
the interpreter and its runtime. The fixture ledger covers the launcher scripts.
See the [transport peer audit](test/PEER-AUDIT.md) for the ordered cases,
namespace and guest evidence, and Haskell migration boundaries.

From a clean checkout with the released API sibling present, use a fresh
output directory and the full comparison commit from the target branch:

```sh
cabal sdist --ignore-project --output-directory="$OUT/cabal"
stack --system-ghc --no-install-ghc --lock-file=error-on-write sdist . --tar-dir "$OUT/stack"
archive=alpaca-trading-client-0.1.0.0.tar.gz
bash scripts/check-python.sh "$BASE" "$OUT/cabal/$archive" "$OUT/stack/$archive"
```

From the Client source tree used to build the Client archive, use a temporary
directory outside both sources. Prepare the locked archive checker before
entering the offline namespace. Pass the original archive paths and the
independently recorded Client hash to replay with no credentials in the
environment.

```sh
stack --stack-yaml stack-source-checks.yaml --system-ghc --no-install-ghc \
    --lock-file=error-on-write build --no-copy-bins source-archive
unshare -Urn bash scripts/replay.sh "$API" "$CLIENT" "$DIGEST"
```

[Replay](scripts/replay.sh) checks both archive digests on bounded copies
before staging. It checks the Client archive against Cabal's source list
and the matching source tree. The published API archive uses its recorded
release digest. The replay runs
`stack test --ghc-options=-Werror` with a read-only lock check, offline
Cabal builds and tests for both packages, installed consumer and negative
probes in a separate package database, Stack Haddock and Hackage docs.
When the build sandbox already has only loopback and no external routes,
run the same command without the outer `unshare -Urn`. The script checks
this restriction. The peer always requires its own fresh namespace.
The transport phase builds a threaded supervisor from the locked
`interactive-process` pin in `stack-source-checks.yaml`. Prepare that
dependency before an offline replay. The replay compiles its packaged
launcher once and uses it for both Stack and Cabal tests. The native namespace and
the optional Debian guest need Linux pidfd support. The independent
Python/OpenSSL peer still checks the TLS wire traffic.
Use GNU tar and gzip. Cabal Simple generates the API interface and the
Client's Hackage-format docs with `haddock --for-hackage`. Missing third-party
Haddocks can cause link warnings. The local docs bundle includes the guide's
local dependencies. It redirects Haddock 2.31's hidden-module links to the
included source and removes unresolved instance method links. Hackage paths
describe a layout only and are checked against local API docs.
The script prints the temporary evidence directory. Keep it private. See the
[inventory](FIXTURES.md) for regeneration. No live evidence, manual
release checks or application opt-in protocol are included.

## Reconcile a single paper submission

The separate manual `paper-submit` flag exposes
`Alpaca.Trading.Paper.Submit`. Use the sibling API pinned in CI.
The released 0.1.0.0 API lacks the buy contract. Both the default build
and the stream-only build leave writes disabled.

`submitPaper credentials buy` **can place a paper order**. It accepts
only an opaque `DayLimitBuy` from `prepareDayLimitBuy`. Verify instrument
eligibility, set risk limits and persist a fresh client order ID and terms
before calling. The caller owns those checks and the journal. Never reuse
an ID for another order. There is no cross-call deduplication.

Each call attempts at most one POST to the fixed paper HTTPS origin.
After a lost reply before the final status, it attempts one GET using
the same client order ID. A fully framed but unverified 200 or 403, a
422 or a server error can also trigger this lookup. Redirects, throttling,
Retry-After, depleted rate hints and broken framing after the final status
stop recovery. Both exchanges use the shared TLS policy, with 30 seconds
per attempt and at most 64 KiB of order or denial JSON.

* `SubmissionNotSent` means the request never reached the send step.
* `SubmissionDenied` requires the exact 403 insufficient-buying-power
  envelope. A duplicate-ID error does not prove rejection.
* `Observed` identifies the source, order UUID and matching observation.
  Check the status, including possible rejection. It can change later.
* `SubmissionUnresolved` means the order may exist or fill. This includes
  a missing, mismatched or failed lookup. Reconcile before any further
  action. Treat caller cancellation or process loss the same way.

Only the isolated TLS test has exercised this path. It creates a private
network and certificate bundle, consumes the exact synthetic POST and
can drop the connection before replying. No provider account is needed.

```sh
unshare -Urn cabal test --offline -fpaper-submit test:paper-submit
```

## Change a limit price or request cancellation

The same default-off `paper-submit` flag enables these paper writes.
Use only current snapshots from the same account, reserve each client ID,
serialize operations and persist intent before dispatch. The caller owns
those checks. Never replay a write after ambiguity or cancellation of the
calling thread. No durable journal or automatic retry is provided.

1. `trackPaper keys buy uuid` performs one GET for the original and checks
   its UUID, client order ID and terms. Stop on missing evidence.
2. Use `prepareReplacement` with the tracked unfilled order, a fresh client
   ID and the new price in cents. `replacePaper` attempts one PATCH. A
   matching reply names a candidate. The Client checks the original and
   candidate with one GET each. Only `ReplacementObserved` confirms the
   change. `ReplacementRejected` reports a rejected successor. Inspect the
   original snapshot for any fills. A later full fill can leave the sequence
   `Unresolved` with both observations retained.
   A missing pair leaves the outcome unresolved. If the reply was lost,
   `recoverReplacementPaper` reads the original by UUID and the successor
   by the reserved client ID without writing. Retain any partial fill on
   the original when the replacement is rejected.
3. `cancelPaper` accepts a new or partially filled original or confirmed
   successor. It attempts one DELETE. A 204 acknowledges the request and a
   422 refuses it. Both can be followed by one GET, plus one more only if
   cancellation is pending. Check the receipt and settlement separately.
   `CancelObserved` retains the shares filled before cancellation.
   `TargetClosed` distinguishes a competing fill or expiration. On
   `Unresolved` the last verified snapshot may be stale. After a lost
   receipt `refreshCancellationPaper` allows one explicit GET without
   repeating the DELETE.

Every exchange uses the fixed paper origin and a 30-second deadline.
A failed or ambiguous write never starts another write. Follow-up reads
stop on throttling, missing evidence or the read bound. The isolated
`paper-submit` suite covers all three operations with synthetic data.
