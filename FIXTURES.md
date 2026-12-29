# Synthetic sources

The Client implementation team prepared these examples on 2026-12-29
against the API archive in the [guide](GUIDE.md) and Trading OpenAPI
3.1.2 (API 2.0.1). Original code, documentation and synthetic inputs
are covered by the [MIT license](LICENSE). External specifications and
tools retain their own terms.

* test/Main.hs invents inputs, refusals and redaction markers. test/peer.py
  supplies independent wire targets, replies, dummy credentials and canaries.
  No captured traffic or provider payloads. The namespace and guest scripts
  use disposable trust material generated with OpenSSL during testing.
* examples/offline-consumer/app/Main.hs constructs synthetic projections
  and includes the guide's typed example. scripts/installed.sh generates
  compile probes. Hpack generates both Cabal files. Stack and Cabal
  record dependency selections without embedding dependency sources.

Regenerate the test, example and script hashes plus the linked guides and notice
from a clean source with
`(find test examples scripts -type f; printf '%s\n' CHANGELOG.md GUIDE.md LICENSE README.md) | LC_ALL=C sort | xargs sha256sum`.
Verify with `python3 scripts/inventory.py`.

```
1aad3839bbf564b5ad58d5e4d2f374765198d401d913f8002aab11ded9490644  CHANGELOG.md
ac5ba1715594090c8a342031bdc5cc3cdea3bd0d70974aa94b55ce4de3f8f7f0  GUIDE.md
f4cdd6f91a7c824d17f86df0009df2f1d31fb073404b8ae7c2939740c56daef8  LICENSE
f7d3ae99a52619f6a043d30bc8aaf5195acde9ccb7f808c243faaac277bbc7a5  README.md
f4cdd6f91a7c824d17f86df0009df2f1d31fb073404b8ae7c2939740c56daef8  examples/offline-consumer/LICENSE
a2d79f484d3349308832887a0d96b1ef940287c4c67f108130fafa8a1b7ecfa6  examples/offline-consumer/app/Main.hs
0fd212ba3277e088ef02e1196d65e6e12ead0fdf7cbf4b97b29221d32b9947ee  examples/offline-consumer/offline-consumer.cabal
78ed3718b0938fd5bf9afa2c0c4dbab81c321d97edfb30df7ca36bca653b5ac3  examples/offline-consumer/package.yaml
49fd9521d852603a6c73b6d77a5b99b1522b0366ccaf5de47116604878ede700  scripts/documentation.py
d178a5445597bd7cc7ee5e55e04772c0a813e65b2ad327d59b6f75c260c6385b  scripts/guest.sh
3af1cefe002ad0fb825a5f5d88cc7de07086be6559f804990452090c85b0c6aa  scripts/installed.sh
fb395690b9d562e32e3f2ee39191a1ce11b3241bbb81183caa7c948a715bb26e  scripts/inventory.py
63ac26eae0e373a09e78fea242baf2d599ebe4fc3ef633ef75c0722c65f4b14c  scripts/isolated.sh
066f1e6e82f47ad6c6fd09a747f3218c4ac08b0439cbfd02d84a584a916cf780  scripts/replay.sh
5dc27889dc99c6a20f91d64d49fb1825b7ea7ceb725cf6b0777076edee821227  test/Main.hs
41ffff0d0f372ce8c65339a8689b7c37e7492d9b44f796d324d74846990eaf99  test/namespace.sh
0405bae2b56668e8afe9f8ceea5c3b7567128719edb3ba1a12fe5be1f189ee74  test/peer.py
```
