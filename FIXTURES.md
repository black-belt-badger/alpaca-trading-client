# Synthetic sources

The Client implementation team prepared these examples on 2026-12-29
against the API archive in the [guide](GUIDE.md) and Trading OpenAPI
3.1.2 (API 2.0.1). Original code, documentation and synthetic inputs
are covered by the [MIT license](LICENSE). External specifications and
tools retain their own terms.

* test/Main.hs invents inputs, refusals and redaction markers.
  test/OrdinaryPeer.hs supplies independent wire targets and ordinary replies.
  The Python peer supplies the remaining transport and certificate cases. Both
  peers check the outbound request and watch for unexpected connections.
  No captured traffic or provider payloads. The namespace and guest scripts
  use disposable trust material generated with OpenSSL during testing.
* `offline/Alpaca/Trading/Paper/Offline/Replay.hs` supplies the invented
  JSON, HTTP status and header fixtures, exact outbound expectations and
  independent final order tuples. `test-offline` supplies the synthetic
  acceptance matrix and assertion perturbations. The shared offline Loopback
  module supplies the scripted WebSocket and REST peers.
* Synthetic original and successor snapshots in `test-submit/Changes.hs`
  exercise price changes, cancellation and competing fills over loopback.
* The opt-in submission peer in `test-submit/Main.hs` uses invented order
  bytes frozen by the Trading API tests. It checks the fixed paper hostname,
  exact synthetic POST and recovery GET, rejection and missing evidence.
* The stream observer and Haskell TLS peer in `test-stream/Main.hs`
  use the shared socket policy and newly invented order events respectively.
  The peer uses an isolated hostname, temporary CA and synthetic key pair.
* examples/offline-consumer/app/Main.hs constructs synthetic projections
  and includes the guide's typed example. scripts/installed.sh generates
  compile probes. Hpack generates both Cabal files. Stack and Cabal
  record dependency selections without embedding dependency sources.

Regenerate the test, example and script hashes plus the linked guides and notice
from a clean source with
`(find offline stream submit test-submit test test-offline test-stream examples scripts -type f; printf '%s\n' CHANGELOG.md GUIDE.md LICENSE README.md) | LC_ALL=C sort | xargs sha256sum`.
Verify with `bash scripts/check-source.sh`.

The post-release check pins the public paper hostname in the local assertions.

```
e46928bb369c5713d0cc95000e2aefb09e03a85fb7815a50e42f1f1855f53542  CHANGELOG.md
dc27d3a4fcda3715e40167e4e36142c86e600d850cbf20bfb37a06de7d0a2f7c  GUIDE.md
f4cdd6f91a7c824d17f86df0009df2f1d31fb073404b8ae7c2939740c56daef8  LICENSE
23e2a991cb7fa9f53e2db053219900bc1bb716faccc394c21d8bebedeb0c0368  README.md
f4cdd6f91a7c824d17f86df0009df2f1d31fb073404b8ae7c2939740c56daef8  examples/offline-consumer/LICENSE
a2d79f484d3349308832887a0d96b1ef940287c4c67f108130fafa8a1b7ecfa6  examples/offline-consumer/app/Main.hs
0fd212ba3277e088ef02e1196d65e6e12ead0fdf7cbf4b97b29221d32b9947ee  examples/offline-consumer/offline-consumer.cabal
78ed3718b0938fd5bf9afa2c0c4dbab81c321d97edfb30df7ca36bca653b5ac3  examples/offline-consumer/package.yaml
51195ce5df1a326e445d681a3594df8d20af28f3f2f7f11085b89edc72289255  offline/Alpaca/Trading/Paper/Offline.hs
88abd003e8a597e273ae9c6b4bf4eb3a18929f5f631471aab9ad3560fe6a0aa7  offline/Alpaca/Trading/Paper/Offline/Driver.hs
dde460daf898de453dffea7b0e3f5dc28e8d289dbf1605d80a462ef5530700c9  offline/Alpaca/Trading/Paper/Offline/Loopback.hs
1dcc1f39f7e8104e9e38501777c94dae112896c8b41b86e28e709e2b3b5d73ac  offline/Alpaca/Trading/Paper/Offline/Orders.hs
ca103c8779b8d512e66b4a40a3d42154356dd448be078d19ab7ed56b9357bd90  offline/Alpaca/Trading/Paper/Offline/PeerWire.hs
9b224bd9f08e0ddd96fd74e779bca56dde36382eb43af2b32e549f746dac67e7  offline/Alpaca/Trading/Paper/Offline/Replay.hs
5d96a65696b2fea9460f2c32b76eab3c51c1baafdf2488e74ef50e0b60cd2421  offline/Alpaca/Trading/Paper/Offline/Session.hs
6ecfeb0abd29c25840c4ba11adcdd539eac6592c5f69a7a0c680bcdb7d58bb6d  scripts/Documentation.hs
f6f0d2f855b3ef4fcc50cb78127d3d3159330a454cffbc8fecd0ee5bfb2390b9  scripts/InstallPlan.hs
81d454aaceb598f342ab13050e3372671150ed1c32e1a09dc4a582aace4876b7  scripts/Inventory.hs
0ce7a256fe8d72386a483ee388b20d6cb3091ce8cdf32b5bafbabcb584402dab  scripts/StageSourceArchive.hs
a81359d0b2641e50e12dac1a11b21668254f3a489c88ad27ee85de09b3bfdd80  scripts/SupervisePeer.hs
231882f4fe6b6637a164b42122cc65eb40c6834314b1449e316ccc94ab8cd2d5  scripts/check-python.sh
739ced1014290f7bd570207a0f471d07440783ddc0feced20359e491a3c2f976  scripts/check-source.sh
ea2f8601df224fb5775fa818a75745101c5492d248f81b5550b8a325685fb113  scripts/guest.sh
b9751862833a9ebb8b6561aae89410dbf8e3394a9e973e7cb28e09791d11e354  scripts/installed.sh
5701d2f8581afbea0082736d6247a6c20401ab511f7dd42c7f7ce2711aca0b4e  scripts/isolated.sh
8657bceaa239823431ef6f9808641f43d863d1832952a56230e52813ae707774  scripts/replay.sh
643897c9fb1a44c8b48c3c8470bb4c9b3633eec57ae159b19a0f88f061b153ee  stream/Alpaca/Trading/Paper/Stream.hs
da87a44ba52f811e739b57eefcfe48479484112dce0fcfeb6103c0eca2eca519  submit/Alpaca/Trading/Paper/Submit.hs
d2355c5deb3b874685eda5774bb673799277aa90a34e23c8b80dd08a65470424  test-offline/Main.hs
110b92d0719e4ab92a3461e0ebd87533510b5ce0467bb8975a799270d1933428  test-offline/WireTest.hs
d28394274afadc27603102160d3975dc7967a2bdbae04be76e744d977d84fe78  test-stream/Main.hs
75e505b5feb2ceae982297eb824d3a3c40d1e676846fa2a6a920922b809bdae8  test-submit/Changes.hs
df8cb57afaef656ea7f2365c9957fd34d5fc85946c94d259ac13550db9722842  test-submit/Main.hs
b3ad6831ca336dd79cd927e39a07d18356243045b6d4387e5edf6c5ad17cc6f1  test/Main.hs
7036bb0eb94391a57db82146c9e338f926f2b40bd03fa5066354c3870a3593b6  test/OrdinaryPeer.hs
0c7cf5a26192093c9c4982034adcacac86e5ea40cf9ce12f88119b8896a4377b  test/PEER-AUDIT.md
fe5cd578ba69c14e32be3a14bf6b4f023c1fa733ecacad7a9f5c149b6e6fb51b  test/namespace.sh
1f5d4e963c53db11160f8723e983cb3a1a39e68aca17c131608935c3edc7376d  test/peer.py
```
