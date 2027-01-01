# alpaca-trading-client

Version 0.1.0.0 for the nine typed paper reads in alpaca-trading-api.
The default build exposes only Alpaca.Trading.Paper. It accepts explicit credentials
and a validated read. It does no account discovery, pagination, writes, streaming,
automatic retries or environment-based configuration.

Published on [Hackage][release] under the MIT license. The first commit
(`8df5c89caa93acafe5fd9398b6e6dc941b0b5612`) contains the files from the original
source archive. Its SHA-256 is `d39e9545ed8c0d4dafeee15b6d392799847064718838509ee90f308785b8425d`.
The Git checkout adds three unreleased, disabled-by-default flags. The
`offline-replay` flag provides synthetic scenarios. The `paper-stream`
flag adds a bounded paper WebSocket observer, tested with local TLS peers only.
The separate `paper-submit` flag permits a single paper write per call with
bounded recovery. Submission, replacement and cancellation have only been\ntested against an isolated TLS peer.
All three require the matching API source described in the guide.

[release]: https://hackage.haskell.org/package/alpaca-trading-client-0.1.0.0

Start with [GUIDE.md](GUIDE.md) and the standalone offline caller in
[examples/offline-consumer/app/Main.hs](examples/offline-consumer/app/Main.hs). See [FIXTURES.md](FIXTURES.md) for the synthetic
inventory, [CHANGELOG.md](CHANGELOG.md) for changes and [LICENSE](LICENSE) for the MIT terms.
The offline example requires no account.

The Demo maintainer verified all nine read operations against a paper account
on 29 December 2026. The Demo's default walkthrough uses synthetic data.
The transport supports only the paper host.

[Demo walkthrough on Hackage][walk]

[walk]: https://hackage.haskell.org/package/alpaca-trading-demo-0.1.0.0/docs/alpaca-trading-demo/Walkthrough.html

## License and scope

The MIT license in [LICENSE](LICENSE) covers original project code, documentation,
examples and synthetic tests. Keep the notice with copies. Dependencies,
tools and third-party assets retain their own terms. This independent
project is not affiliated with or endorsed by Alpaca. Names and protocol
identifiers describe interoperability. No trademark rights, data access
or account permissions are granted.
