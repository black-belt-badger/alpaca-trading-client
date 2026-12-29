# alpaca-trading-client

Version 0.1.0.0 candidate for the nine typed paper reads in alpaca-trading-api.
The only exposed module is Alpaca.Trading.Paper. It accepts explicit credentials
and a validated read. It does no account discovery, pagination, writes, streaming,
automatic retries or environment-based configuration.

On Hackage, go to **Downloads** and choose **browse** next to the
source archive. All file paths below start at the package root.

Start with `GUIDE.md` and the standalone offline caller in
`examples/offline-consumer/app/Main.hs`. See `FIXTURES.md` for the synthetic
inventory, `CHANGELOG.md` for changes and `LICENSE` for the MIT terms.
No account, entitlement, paper run or release is implied.

## License and scope

The MIT license in `LICENSE` covers original project code, documentation,
examples and synthetic tests. Keep the notice with copies. Dependencies,
tools and third-party assets retain their own terms. This independent
project is not affiliated with or endorsed by Alpaca. Names and protocol
identifiers describe interoperability. No trademark rights, data access
or account permissions are granted.
