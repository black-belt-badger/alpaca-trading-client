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
* `offline/Alpaca/Trading/Paper/Offline/Replay.hs` supplies the invented
  JSON, HTTP status and header fixtures, exact outbound expectations and
  independent final order tuples. `test-offline` supplies the synthetic
  acceptance matrix, loopback byte fixtures and assertion perturbations.
* examples/offline-consumer/app/Main.hs constructs synthetic projections
  and includes the guide's typed example. scripts/installed.sh generates
  compile probes. Hpack generates both Cabal files. Stack and Cabal
  record dependency selections without embedding dependency sources.

Regenerate the test, example and script hashes plus the linked guides and notice
from a clean source with
`(find offline test test-offline examples scripts -type f; printf '%s\n' CHANGELOG.md GUIDE.md LICENSE README.md) | LC_ALL=C sort | xargs sha256sum`.
Verify with `bash scripts/check-source.sh`.

The post-release check pins the public paper hostname in the local assertions.

```
1aad3839bbf564b5ad58d5e4d2f374765198d401d913f8002aab11ded9490644  CHANGELOG.md
bdf635b36a7550ec95cdc8ef632061a2f95723d2c6d637153311f2f03906ac33  GUIDE.md
f4cdd6f91a7c824d17f86df0009df2f1d31fb073404b8ae7c2939740c56daef8  LICENSE
e87768bb7f37f8b4d4c38ed3712855a39838ec5a2999d4a571ec9206f235477a  README.md
f4cdd6f91a7c824d17f86df0009df2f1d31fb073404b8ae7c2939740c56daef8  examples/offline-consumer/LICENSE
a2d79f484d3349308832887a0d96b1ef940287c4c67f108130fafa8a1b7ecfa6  examples/offline-consumer/app/Main.hs
0fd212ba3277e088ef02e1196d65e6e12ead0fdf7cbf4b97b29221d32b9947ee  examples/offline-consumer/offline-consumer.cabal
78ed3718b0938fd5bf9afa2c0c4dbab81c321d97edfb30df7ca36bca653b5ac3  examples/offline-consumer/package.yaml
a421eaaf46c7150ef5f3956d114e4b0e5b3ec09d295dce68ade3a003132cf442  offline/Alpaca/Trading/Paper/Offline.hs
88abd003e8a597e273ae9c6b4bf4eb3a18929f5f631471aab9ad3560fe6a0aa7  offline/Alpaca/Trading/Paper/Offline/Driver.hs
1dcc1f39f7e8104e9e38501777c94dae112896c8b41b86e28e709e2b3b5d73ac  offline/Alpaca/Trading/Paper/Offline/Orders.hs
ca103c8779b8d512e66b4a40a3d42154356dd448be078d19ab7ed56b9357bd90  offline/Alpaca/Trading/Paper/Offline/PeerWire.hs
9b224bd9f08e0ddd96fd74e779bca56dde36382eb43af2b32e549f746dac67e7  offline/Alpaca/Trading/Paper/Offline/Replay.hs
5d96a65696b2fea9460f2c32b76eab3c51c1baafdf2488e74ef50e0b60cd2421  offline/Alpaca/Trading/Paper/Offline/Session.hs
2b1bc1d361e96f4d8de85806adcc62b9f3ff081421aad9af6f933dbc1fd6b3e4  scripts/Documentation.hs
f6f0d2f855b3ef4fcc50cb78127d3d3159330a454cffbc8fecd0ee5bfb2390b9  scripts/InstallPlan.hs
98136fb104aac3c67ad88e38bb3f018e5cfe22af918a4e41c601e6f531872c77  scripts/Inventory.hs
739ced1014290f7bd570207a0f471d07440783ddc0feced20359e491a3c2f976  scripts/check-source.sh
d178a5445597bd7cc7ee5e55e04772c0a813e65b2ad327d59b6f75c260c6385b  scripts/guest.sh
b9751862833a9ebb8b6561aae89410dbf8e3394a9e973e7cb28e09791d11e354  scripts/installed.sh
63ac26eae0e373a09e78fea242baf2d599ebe4fc3ef633ef75c0722c65f4b14c  scripts/isolated.sh
3ccc6b21316361fa6aea46a05cd6234fba6af36b98aefc988631a9cd8eaa23c9  scripts/replay.sh
d2355c5deb3b874685eda5774bb673799277aa90a34e23c8b80dd08a65470424  test-offline/Main.hs
f6c9a82af0894e906a3966095c2712fc8774cc9e4d3e513e49799530a1135f13  test-offline/WireTest.hs
c430e7aef60824639b09a3422e844b0e7d4b2a375d76177813438aa443455fbb  test/Main.hs
41ffff0d0f372ce8c65339a8689b7c37e7492d9b44f796d324d74846990eaf99  test/namespace.sh
0405bae2b56668e8afe9f8ceea5c3b7567128719edb3ba1a12fe5be1f189ee74  test/peer.py
```
