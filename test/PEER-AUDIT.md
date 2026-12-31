# Trading Client transport peer audit

The contracts binary runs an ordinary Haskell peer and then an independent
Python/OpenSSL transport peer in separate loopback-only namespaces. This
audit covers the transport phase at Client
`24cbb3bb24bf3d23a67b6f698438ad50f05e6d83`. The 79 ordinary Haskell
connections and exact requests are separate.

## Ordered transport cases

Connection numbers below are one-based ordinals from `attempts` in
`test/peer.py`. Each exact request is counted only after comparing the full
bytes and checking that the TLS read has no pending request bytes. The
numbered cases that reach HTTP all use the same synthetic positions request.
Line numbers refer to the audited revision. Labels such as timeout and
cancellation describe asserted outcomes.

| Connections | Exact requests | Peer lines | Evidence |
| --- | ---: | --- | --- |
| 1–4 | 4 | 249–250 | Refusal of four unsupported encoding combinations. |
| 5–7 | 3 | 251–253 | Informational replies before a final response, fragmented chunk delivery, and identity encoding and header whitespace. |
| 8–13 | 6 | 254–257 | Invalid status or response syntax and refusal of a body on an informational response. |
| 14–25 | 12 | 258–262 | Length and transfer framing validation, malformed header fields, and line, field-count, and aggregate header limits. |
| 26–29 | 4 | 263–265 | Invalid chunks, delimiters, and framing fields in trailers. |
| 30–34 | 5 | 266–268 | Incomplete fixed-length and chunked responses and a truncated header. |
| 35–37 | 3 | 269–271 | Empty or informational-only response refusal, then success of close-delimited content with a clean TLS shutdown. |
| 38–41 | 4 | 272–275 | Body budget at and above the limit, including fixed-length, chunked, and close-delimited paths. |
| 42–58 | 17 | 276–288 | Fixed-length response boundary. Case 42 checks surplus in the same record, 43–50 exercise TLS 1.2, and 51–58 exercise TLS 1.3. |
| 59–75 | 17 | 276–288 | Chunked response boundary. Case 59 checks surplus in the same record, 60–67 exercise TLS 1.2, and 68–75 exercise TLS 1.3. |
| 76–77 | 2 | 289–290 | Deadline and cancellation with a partial following TLS record queued. |
| 78–80 | 3 | 293–295 | Production body limit, very large declared length, and the reduced informational-response budget. |
| 81–84 | 4 | 296–299 | Exact line-length and field-count boundaries and one-over rejection. |
| 85–86 | 0 | 301–302 | Certificate rejection for the wrong hostname and for an untrusted issuer. |
| 87 | 0 | 303–311 | Deadline during the TLS handshake, with cleanup before any HTTP request. |
| 88–90 | 3 | 312–316 | Cancellation during body read, whole-request deadline while the peer keeps sending, and success of the next operation. |
| **90 total** | **87** | | |

For each framing and TLS version pair in the two 17-case groups, the
eight cases cover a two-record response without and with surplus, four
shutdown delivery patterns, and two split surplus-record patterns. The peer
checks SNI, the expected Client result, absence of an SSL key log, and
unexpected connections. The final empty trust bundle must return
`SetupFailed` with no connection. The three listener probes are preflight
canaries excluded from the count. The peer also checks for quiet child
shutdown and late traffic.

## Migration boundaries

- **Move supervision to Haskell first.** Haskell can own the child process,
  command sequencing, bounded result reads, expected-result comparison,
  cleanup, and case receipts. Keep readiness, request observation, and
  cancellation triggers synchronized with the peer. Keep disposable
  namespace trust and the guest's network isolation intact.
- **Move fixture data and pure assertions separately.** Case identifiers,
  expected outcomes, size boundaries, and framing fixtures can be Haskell
  data. Add parser-level coverage where useful. Keep a wire replay for the
  same cases until the replacement demonstrates equivalent observations.
- **Retain an independent transport oracle.** Python's SSL bindings and
  OpenSSL currently provide independent certificate handling, TLS record
  layout, shutdown, and close behavior. Keep the negotiated-version and
  record-boundary matrix, byte-for-byte requests, extra-traffic canaries,
  and live cancellation and deadline checks in an independent peer.
  Changing the orchestration language alone leaves the peer and its
  interpreter provisioned.

A successor should preserve the 90 connection outcomes and 87 exact requests,
including the three pre-HTTP cases and the zero-connection setup failure.
Compare ordered results in both launch paths, keep both canaries and failure
checks, and verify that the guest completes. Review interpreter provisioning
and the Python guard baseline when the independent peer has a replacement.

## Verified parity

Both unmodified runs used the same contracts binary built with Stack 3.11.1
and GHC 9.10.3. The guest used Debian kernel 6.12.122 and QEMU 10.0.13
with no network adapter. Both passed with the same nine ordered PASS
lines and zero extra traffic. The guest emitted `PEER_SUITE_COMPLETE`.

A separate scratch export kept the same binary and added a trace in
`answer` after the outcome, extra-traffic, and key-log assertions.
It recorded the connection and request counters, source line, driver,
expected result, and TLS mode fields. The namespace and guest traces
matched byte for byte after serial CR removal. Their 91 rows include
the final zero-connection `SetupFailed` result. The ordered trace
SHA-256 was
`d52237e56789dc2adcd528ed55b187f81ed3ff830866888dca745b346927200a`.

## Reproduction

From a clean source checkout with the released API archive unpacked as
`../alpaca-trading-api`, use the locked Stack plan and build the contracts
test once. Set `OUT` to an existing scratch directory. The API archive SHA-256 is
`f6054a1aacb9462ffc9592e3572ef75ae5f41638ddaa69f787c36f5126f8de8e`.

```sh
stack --system-ghc --no-install-ghc --lock-file=error-on-write \
    test alpaca-trading-client:test:contracts --no-run-tests --ghc-options=-Werror
binary=$(find .stack-work/dist -type f -path '*/build/contracts/contracts' -executable -print -quit)
env -u PAPER_TEST_KERNEL "$binary" >"$OUT/namespace.log" 2>&1
PAPER_TEST_KERNEL=/boot/vmlinuz-6.12.122+deb13-amd64 "$binary" >"$OUT/guest.log" 2>&1
sed -n '/^PASS /p' "$OUT/namespace.log" >"$OUT/namespace.pass"
sed -n 's/\r$//; /^PASS /p' "$OUT/guest.log" >"$OUT/guest.pass"
diff -u "$OUT/namespace.pass" "$OUT/guest.pass"
grep -q '^PEER_SUITE_COMPLETE' "$OUT/guest.log"
```
