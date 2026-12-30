module WireTest (wireTests) where

import Alpaca.Trading.Paper.Offline.Driver
import Alpaca.Trading.Paper.Offline.Orders (Freshness(RestConfirmed, Uncertain), blocked, freshness)
import Alpaca.Trading.Paper.Offline.PeerWire
import Alpaca.Trading.Paper.Offline.Replay
import Alpaca.Trading.Paper.Offline.Session
import Alpaca.Trading.Paper.Response (PaperError(TransportFailed, BodyTooLarge))
import Alpaca.Trading.Read (Failure(MalformedSuccess), Presence(..), decodeResponse)
import Alpaca.Trading.TradeUpdates (FillKind(PartialFill))
import Control.Concurrent (MVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, writeTVar)
import Control.Concurrent.Async (async, cancel, concurrently_)
import Control.Exception (IOException, bracket, bracketOnError, catch, finally)
import Control.Monad (forM_, replicateM, unless, void, when)
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text.Encoding (encodeUtf8)
import qualified Network.Socket as S
import qualified Network.Socket.ByteString as Socket
import System.Timeout (timeout)

check :: String -> Bool -> IO ()
check label = flip unless (fail label)

upgradeReply :: B.ByteString
upgradeReply = "HTTP/1.1 101 Switching Protocols\r\n"
  <> "Upgrade: websocket\r\nConnection: keep-alive, Upgrade\r\n"
  <> "Sec-WebSocket-Accept: hqrDPGlS0qI6a1yXaNVAHsTjkK4=\r\n"

requestUpgrade :: B.ByteString
requestUpgrade = "GET /stream HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: Upgrade\r\n"
  <> "Upgrade: websocket\r\nSec-WebSocket-Version: 13\r\n"
  <> "Sec-WebSocket-Key: cGFwZXItZGVtby1rZXkuLg==\r\n\r\n"

wireTests :: IO ()
wireTests = do
  limits
  mailboxBounds
  workerDeadline
  readerFault
  isolated
  bound <- timeout (seconds 5) (loopback False >> loopback True)
  check "loopback replay and exact-deadline boundary completed" (bound == Just ())
  openPriority
  refusedUpgrades
  stalledQuota
  stalledNotFound
  controlOrder
  writeDuringRetirement
  cancellation
  writeCancellation

mailboxBounds :: IO ()
mailboxBounds = do
  queue <- mailbox
  receipts <- replicateM 64 (publish queue 1 (Received 1 ack))
  more <- publish queue 1 (Received 1 ack)
  completed <- publish queue 1 (Completed 1 (Left (TransportFailed Nothing)))
  ready <- sample queue
  reopened <- publish queue 2 (Upgraded 2)
  fresh <- takeMessage queue
  check "overflow purges old data, retains REST and permits the next epoch" $
    and receipts && not more && completed && reopened && case (ready, fresh) of
      ([Lost 1 QueueFull, Completed 1 _], Upgraded 2) -> True
      _ -> False
  clock <- newTVarIO (seconds 25 - 1)
  publishPong queue clock 2 7
  atomically (writeTVar clock (seconds 25))
  publishPong queue clock 2 7
  pending <- samplePriority queue
  check "timer snapshot preserves the earliest matching pong" $
    case pending of
      [Pong 2 7 published] -> published == seconds 25 - 1
      _ -> False


workerDeadline :: IO ()
workerDeadline = forM_ scenarios $ \(lateResult, terminal, duringRetirement) -> do
  queue <- mailbox
  clock <- newTVarIO 0
  ready <- newEmptyMVar
  posted <- newEmptyMVar
  released <- newIORef False
  let readFixture job _
        | ticket job == 1 = takeMVar ready >> pure (lateResult job)
        | otherwise = pure (Right (decodeResponse (readRequest job) 200 [] baseline))
      post input = do
        case input of
          Completed 1 _ | duringRetirement ->
            let earlier = trade "new" (orderBody (OrderBody a "accepted" t1 "\"0.00\"" [])) []
            in publish queue 1 (Received 1 earlier) >>= check "frame published before raced completion"
          _ -> pure ()
        publishCompletion queue clock input >>= check "deadline case publishes once"
        case input of
          Completed 1 _ -> putMVar posted ()
          _ -> pure ()
      advance tick = do
        atomically (writeTVar clock tick)
        when (tick == seconds 30 && not duringRetirement) release
      release = do
        first <- atomicModifyIORef' released (\sent -> (True, not sent))
        when first (putMVar ready () >> takeMVar posted)
      drain = if duringRetirement then release >> pure [] else sample queue
      transport = scriptedTransport
        { setPeerClock = advance, readPeer = Just readFixture, publishRead = Just post
        , peerSignals = samplePriority queue, peerDrain = drain
        , retireRead = retireCompletion queue }
      get number = Reading number 1 "GET" "/v2/orders/10000000-0000-4000-8000-000000000001" (seconds 30)
      completion = case terminal of
        Just reason -> [Turn (seconds 30) [] [Closing 1, InPhase (Stopped reason)]]
        Nothing ->
          [ Turn (seconds 30) [] [get 2], Turn (seconds 30) [Peer (takeMessage queue)] [] ]
  final <- runWithTransport transport (const id) [a] $
    [ Turn 0 [Event (Upgraded 1)] [InPhase Authorizing, Sending 1 (seconds 5) authIn]
    , Turn 0 [Event (Received 1 authOK)] [InPhase Subscribing, Sending 1 (seconds 5) listenIn]
    , Turn 0 [Event (Received 1 ack)] [InPhase Subscribed, get 1]
    , Turn (seconds 20) [] [Pinging 1 1 (seconds 25)]
    , Turn (seconds 21) [Event (Pong 1 1 (seconds 21))] []
    ] ++ completion
  check "late result preserves fatal classification without confirming or retrying" $
    case terminal of
      Just reason -> phase final == Stopped reason && readCount final == 1
        && map freshness (orders final) == [Uncertain]
        && map finalView (orders final) ==
             [if duringRetirement then Just (View "accepted" "0.00" Missing t1) else Nothing]
      Nothing -> readCount final == 2 && map freshness (orders final) == [RestConfirmed]
        && map finalView (orders final) == [Just (View "new" "0.00" ExplicitNull t0)]
  where
    projected headers body job = Right (decodeResponse (readRequest job) 200 headers body)
    scenarios =
      [ (projected [] finalA, Nothing, False)
      , (projected [("X-RateLimit-Remaining", "0")] finalA, Just QuotaStopped, False)
      , (projected [("X-RateLimit-Remaining", "0")] finalA, Just QuotaStopped, True)
      , (projected [] "invalid-json", Just (RestRejected MalformedSuccess), False)
      , (const (Left (BodyTooLarge 200)), Just (LocalReadFailed (BodyTooLarge 200)), False)
      , (const (Left (TransportFailed Nothing)), Just (LocalReadFailed (TransportFailed Nothing)), False)
      ]

readerFault :: IO ()
readerFault = do
  queue <- mailbox
  readPeerSafely queue 1 (ioError (userError "synthetic reset with payload canary"))
  notifications <- samplePriority queue
  check "synchronous reader failure publishes redacted connection loss" $
    case notifications of [Lost 1 TransportLost] -> True; _ -> False


isolated :: IO ()
isolated = do
  devices <- map (filter (/= ' ') . takeWhile (/= ':')) . drop 2 . lines <$> readFile "/proc/net/dev"
  routes <- map words . drop 1 . lines <$> readFile "/proc/net/route"
  routes6 <- map words . lines <$> readFile "/proc/net/ipv6_route"
  check "loopback-only test namespace" (devices == ["lo"] &&
    all (\route -> take 1 route == ["lo"]) routes &&
    all (\route -> not (null route) && last route == "lo") routes6)

source :: B.ByteString -> IO (Pull, IO Int)
source bytes = do
  ref <- newIORef bytes
  let pull n = atomicModifyIORef' ref (\rest -> let (part, more) = B.splitAt n rest in (more,part))
  pure (pull, (B.length bytes -) . B.length <$> readIORef ref)

simpleFrame :: Bool -> Int -> B.ByteString -> B.ByteString
simpleFrame final op bytes = B.pack (fromIntegral (if final then op .|. 128 else op) : len) <> bytes
  where
    n = B.length bytes
    len
      | n < 126 = [fromIntegral n]
      | n < 65536 = [126, fromIntegral (n `div` 256), fromIntegral n]
      | otherwise = [127, 0, 0, 0, 0, 0, fromIntegral (n `div` 65536), fromIntegral (n `div` 256), fromIntegral n]

limits :: IO ()
limits = do
  let field n = "X:" <> B.replicate (n - 2) 32 <> "\r\n"
      exactHeader = upgradeReply <> B.concat (replicate 3 (field 4094))
        <> field (16384 - B.length upgradeReply - 3 * 4096 - 4) <> "\r\n"
      fields n = upgradeReply <> B.concat (replicate n (field 2)) <> "\r\n"
      checkHeader raw expected = do
        (pull, consumed) <- source raw
        verdict <- upgrade pull
        bytes <- consumed
        check "upgrade wire limits and exact preallocation" $
          verdict == expected && bytes <= 16384
  check "header fixture size" (B.length exactHeader == 16384)
  checkHeader exactHeader Accepted
  checkHeader (B.take (B.length exactHeader - 4) exactHeader <> " \r\n\r\n") UpgradeLimit
  checkHeader (fields 61) Accepted
  checkHeader (fields 62) UpgradeLimit
  checkHeader (upgradeReply <> field 4094 <> "\r\n") Accepted
  checkHeader (upgradeReply <> field 4095 <> "\r\n") UpgradeLimit
  checkHeader "HTTP/1.1 429 Rate limit\r\n\r\n" UpgradeQuota
  let informational = "HTTP/1.1 103 Early Hints\r\nX-Hint: synthetic\r\n\r\n"
  checkHeader (informational <> upgradeReply <> "\r\n") Accepted
  checkHeader (informational <> "HTTP/1.1 429 Rate limit\r\n\r\n") UpgradeQuota
  checkHeader (informational <> exactHeader) UpgradeLimit
  checkHeader (informational <> fields 61) UpgradeLimit
  checkHeader (upgradeReply <> "Sec-WebSocket-Extensions: compression\r\n\r\n") UpgradeInvalid
  let limit = 65536
      prefix = simpleFrame False 2 (B.replicate 65000 32)
      middle = simpleFrame True 10 "pong"
      normal = simpleFrame True 0 (B.replicate (limit - 65000) 32)
      larger = simpleFrame True 0 (B.replicate (limit - 65000 + 1) 32)
      count n = simpleFrame False 2 "x" <> B.concat (replicate (n - 2) (simpleFrame False 0 "x"))
                <> simpleFrame True 0 "x"
  (pull, consumed) <- source (prefix <> middle <> normal)
  message <- receive pull
  case message of
    Right (PeerPong "pong", proceed) -> do
      combined <- nextPeer proceed
      case combined of
        Right (JsonMessage body, _) -> check "interleaved pong at inclusive message bound" (B.length body == limit)
        _ -> fail "fragment continuation missing"
    _ -> fail "interleaved pong missing"
  check "received exact wire bytes" . (== B.length (prefix <> middle <> normal)) =<< consumed
  (p1, used1) <- source (prefix <> larger)
  tooLarge <- receive p1
  check "declared bytes rejected before payload read" =<<
    ((&& isFrameLimit tooLarge) . (== B.length prefix + 4) <$> used1)
  (p2, _) <- source (count 64)
  assembled <- receive p2
  case assembled of
    Right (JsonMessage body, _) -> check "64 fragments exactly" (body == B.replicate 64 120)
    _ -> fail "64-fragment fixture rejected"
  (p3, used3) <- source (count 65)
  tooMany <- receive p3
  check "next fragment rejected before payload read" =<<
    ((&& isFrameLimit tooMany) . (== B.length (count 65) - 1) <$> used3)
  (p4, _) <- source (B.pack [194, 0])
  rsv <- receive p4
  case rsv of
    Left FrameProtocol -> pure ()
    _ -> fail "extension bit accepted"
  where
    isFrameLimit (Left FrameLimit) = True
    isFrameLimit _ = False

-- One reader per socket feeds the same managed driver used by scripted
-- replay. Two listeners serve exactly two upgrades and two REST requests.
loopback :: Bool -> IO ()
loopback atDeadline = withListener $ \streamListener streamAddress ->
  withListener $ \restListener restAddress -> do
    inbox <- mailbox
    socketOwner <- newIORef Nothing
    scheduledPing <- newIORef Nothing
    virtualClock <- newTVarIO 0
    signalEof <- newEmptyMVar
    signalTrade <- newEmptyMVar
    signalPong <- newEmptyMVar
    allowControlReply <- newEmptyMVar
    upgradeValidated <- newEmptyMVar
    allowOpenReturn <- newEmptyMVar
    let close epoch = do
          current <- atomicModifyIORef' socketOwner (\owned -> (Nothing, owned))
          case current of
            Just (owner, socket, reader) | owner == epoch ->
              (cancel reader `finally` S.close socket) `finally` discardSocket inbox epoch
            Nothing -> pure ()
            _ -> fail "unexpected loopback close"
        open epoch _ = Just $ bracketOnError (openSocket streamAddress) S.close $ \socket -> do
          Socket.sendAll socket requestUpgrade
          notification <- upgradeInput epoch (Socket.recv socket)
          case notification of
            Upgraded _ -> do
              putMVar upgradeValidated epoch
              takeMVar allowOpenReturn
              reader <- async (readPeerSafely inbox epoch
                (pump inbox scheduledPing virtualClock socket epoch (receive (Socket.recv socket))))
              writeIORef socketOwner (Just (epoch, socket, reader))
            _ -> S.close socket
          pure notification
        use epoch action = do
          current <- readIORef socketOwner
          case current of
            Just (owner, socket, _) | owner == epoch -> action socket
            _ -> fail "unexpected loopback socket action"
        write epoch _ raw = pure (Pending (use epoch (\socket -> sendMasked socket raw)))
        ping epoch token _ = pure $ Pending $ use epoch $ \socket -> do
          writeIORef scheduledPing (Just (epoch, token))
          sendMaskedFrame socket 9 (C.pack (show token))
        rest job status = fixtureExchange job status $ \receiveResponse ->
          bracket (openSocket restAddress) S.close $ \socket -> do
            case summary (Get job) of
              Reading number epoch "GET" target limit -> do
                check "loopback GET budget and epoch" (number == epoch && limit == seconds 30)
                Socket.sendAll socket ("GET " <> encodeUtf8 target <> " HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n")
                S.shutdown socket S.ShutdownSend
              _ -> fail "unexpected loopback read shape"
            receiveResponse (Socket.recv socket 29) (pure False)
        transport = Transport open write ping close (Just rest) (atomically . writeTVar virtualClock)
          (pure []) (sample inbox)
          (Just (\input -> publishCompletion inbox virtualClock input >>= check "one REST publication"))
          (retireCompletion inbox) (Just inbox)
        event = WireMessage
        releaseReply = Peer (putMVar allowControlReply () >> takeMessage inbox)
        acceptUpgrade epoch = Peer $ do
          validated <- takeMVar upgradeValidated
          check "expected upgrade epoch validated" (validated == epoch)
          pending <- sample inbox
          check "upgrade not published while open action is gated" (null pending)
          putMVar allowOpenReturn ()
          takeMessage inbox
        authorize epoch time =
          [ Turn (seconds time) [acceptUpgrade epoch] [InPhase Authorizing, Sending epoch (seconds (time + 5)) authIn]
          , Turn (seconds time) [AwaitWrite, event, releaseReply] [InPhase Subscribing, Sending epoch (seconds (time + 5)) listenIn]
          ]
        get number = Reading number number "GET" "/v2/orders/10000000-0000-4000-8000-000000000001" (seconds 30)
        run = do
          final <- runWithTransport transport (const id) [a] $
            authorize 1 0 ++
            [ Turn 0 [AwaitWrite, event, releaseReply] []
            , Turn 0 [event] [InPhase Subscribed, get 1]
            , Turn 0 [event] []
            , Turn 0 [Peer (putMVar signalTrade () >> takeMessage inbox)] [Observed a "wire-execution" PartialFill t1 "0.100" "12.000"]
            , Turn (seconds 1) [Peer (putMVar signalEof () >> takeMessage inbox)]
                [SawGap TransportLost, Closing 1, InPhase Backoff]
            , Turn (seconds 2) [] [InPhase Connecting, Opening 2 (seconds 7)]
            ] ++ authorize 2 2 ++
            [ Turn (seconds 2) [AwaitWrite, event, releaseReply] [InPhase Subscribed, get 2]
            , Turn (seconds 2) [event] []
            , Turn (seconds 22) [] [Pinging 2 1 (seconds 27)]
            ] ++ if atDeadline then
              [ Turn (seconds 27) [AwaitWrite, Peer (putMVar signalPong () >> takeMessage inbox)]
                  [SawGap HeartbeatLost, Closing 2, InPhase Backoff]
              ] else
              [ Turn (seconds 22) [AwaitWrite, Peer (putMVar signalPong () >> takeMessage inbox)] []
              , Turn (seconds 22) [Event StopCaller] [Closing 2, InPhase (Stopped Cancelled)]
              ]
          check "loopback confirmed exact REST tuple" $
            readCount final == 2 && map freshness (orders final) ==
              [if atDeadline then Uncertain else RestConfirmed]
            && map finalView (orders final) ==
               [Just (View "filled" "0.3000" (Present "12.3400") "2027-01-02T03:04:03Z")]
        streamPlans = do
          acceptPeer streamListener $ \socket -> do
            streamHello allowControlReply socket
            Socket.sendAll socket (simpleFrame True 2 binaryTrade <> simpleFrame True 2 ack)
            takeMVar signalTrade
            Socket.sendAll socket (simpleFrame True 2 binaryTrade)
            takeMVar signalEof
            S.shutdown socket S.ShutdownSend
            expectEof socket
          acceptPeer streamListener $ \socket -> do
            streamHello allowControlReply socket
            Socket.sendAll socket (simpleFrame True 1 ack)
            requireMaskedFrame socket 9 "1"
            takeMVar signalPong
            Socket.sendAll socket (simpleFrame True 10 "1")
            expectEof socket
          noMore streamListener
        restPlans = do
          acceptPeer restListener (serveRest baseline)
          acceptPeer restListener (serveRest finalA)
          noMore restListener
    concurrently_ run (concurrently_ streamPlans restPlans)
  where
    streamHello :: MVar () -> S.Socket -> IO ()
    streamHello allowControlReply socket = do
      request <- readHeader socket requestUpgrade
      check "exact loopback upgrade request" (request == requestUpgrade)
      Socket.sendAll socket (upgradeReply <> "\r\n")
      requireMasked socket authIn
      takeMVar allowControlReply
      Socket.sendAll socket (simpleFrame True 1 authOK)
      requireMasked socket listenIn
      takeMVar allowControlReply
    binaryTrade = trade "partial_fill"
      (orderBody (OrderBody a "partially_filled" t1 "\"0.1000\"" ["\"filled_avg_price\":\"12.0000\""]))
      (execution "wire-execution" t1 "0.100" "12.000")
    serveRest body socket = do
      let expected = "GET /v2/orders/10000000-0000-4000-8000-000000000001 HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"
      actual <- readHeader socket expected
      check "expected loopback method and path" (actual == expected)
      expectEof socket
      Socket.sendAll socket (result body)
    noMore listener = do
      unexpected <- timeout 10000 (S.accept listener)
      case unexpected of
        Just (socket, _) -> S.close socket >> fail "unexpected additional loopback connection"
        Nothing -> pure ()

openPriority :: IO ()
openPriority = forM_ cases $ \(now, interrupts, expected) -> do
  started <- newEmptyMVar
  stalled <- newEmptyMVar
  joined <- newEmptyMVar
  let transport = scriptedTransport
        { openPeer = \epoch _ -> Just $
            (putMVar started () >> takeMVar stalled >> pure (Upgraded epoch))
              `finally` putMVar joined ()
        , closePeer = \_ -> takeMVar joined
        }
      awaitOpen = Peer (takeMVar started >> pure (Upgraded 0))
  finished <- timeout (seconds 2) $ runWithTransport transport (const id) [a]
    [Turn 0 [awaitOpen] [], Turn now (map Event (Upgraded 1 : interrupts)) expected]
  case finished of
    Just final -> check "higher priority retires a gated open without a read" (readCount final == 0)
    Nothing -> fail "higher priority did not retire the gated open"
  where
    cases =
      [ (0, [StopCaller], [Closing 1, InPhase (Stopped Cancelled)])
      , (0, [Lost 1 TransportLost], [SawGap TransportLost, Closing 1, InPhase Backoff])
      , (seconds 5, [], [SawGap PhaseTimeout, Closing 1, InPhase Backoff])
      ]

-- A complete status line is retained while the next socket read is blocked
-- on headers. Drive the coordinator clock instead of waiting for wall time.
stalledQuota :: IO ()
stalledQuota = forM_ [False, True] $ \reconnect ->
  withListener $ \listener address -> do
    parsingHeaders <- newEmptyMVar
    let fetch job status = fixtureExchange job status $ \receiveResponse ->
          bracket (openSocket address) S.close $ \socket -> do
            Socket.sendAll socket request
            let pull = do
                  final <- readIORef status
                  when (final == Just 429) (void (tryPutMVar parsingHeaders ()))
                  Socket.recv socket 128
            receiveResponse pull (pure False)
        request = "GET /v2/orders/10000000-0000-4000-8000-000000000001 HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"
        transport = scriptedTransport {readPeer = Just fetch}
        authorize epoch time afterAck =
          [ Turn time [Event (Upgraded epoch)] [InPhase Authorizing, Sending epoch (time + seconds 5) authIn]
          , Turn time [Event (Received epoch authOK)] [InPhase Subscribing, Sending epoch (time + seconds 5) listenIn]
          , Turn time [Event (Received epoch ack)] (InPhase Subscribed : afterAck)
          ]
        (activeEpoch, subscribedAt, recovery) = if reconnect
          then (2, seconds 2,
            [ Turn (seconds 1) [Event (Lost 1 TransportLost)] [SawGap TransportLost, Closing 1, InPhase Backoff]
            , Turn (seconds 2) [] [InPhase Connecting, Opening 2 (seconds 7)]
            ] ++ authorize 2 (seconds 2) [])
          else (1, 0, [])
        client = do
          final <- runWithTransport transport (const id) [a,b] $
            authorize 1 0 [Reading 1 1 "GET" "/v2/orders/10000000-0000-4000-8000-000000000001" (seconds 30)]
            ++ recovery ++
            [ Turn (subscribedAt + seconds 20) [] [Pinging activeEpoch 1 (subscribedAt + seconds 25)]
            , Turn (subscribedAt + seconds 21) [Event (Pong activeEpoch 1 (subscribedAt + seconds 21))] []
            , Turn (seconds 30) [Peer (readMVar parsingHeaders >> pure (Received activeEpoch ack))]
                [Closing activeEpoch, InPhase (Stopped QuotaStopped)]
            , Turn (seconds 31) [] []
            ]
          check "stalled final 429 stops both tracked orders after exactly one GET" $
            currentEpoch final == activeEpoch && phase final == Stopped QuotaStopped && readCount final == 1
            && map freshness (orders final) == [Uncertain, Uncertain]
        server = acceptPeer listener $ \socket -> do
          actual <- readHeader socket request
          check "exact stalled quota GET" (actual == request)
          Socket.sendAll socket "HTTP/1.1 429 Rate limit\r\n"
          expectEof socket
    finished <- timeout (seconds 5) (concurrently_ client server)
    check "stalled quota fixture completed and joined the GET" (finished == Just ())
    extra <- timeout 10000 (S.accept listener)
    case extra of
      Just (socket, _) -> S.close socket >> fail "extra loopback GET after stalled quota"
      Nothing -> pure ()

-- A retained final 404 blocks the current generation at the worker deadline.
-- Advancing the generation or reconnecting must leave the order eligible.
stalledNotFound :: IO ()
stalledNotFound = forM_ ["current", "new-generation", "new-epoch" :: String] $ \scenario ->
  withListener $ \listener address -> do
    parsingHeaders <- newEmptyMVar
    queue <- mailbox
    let fetch job status = fixtureExchange job status $ \receiveResponse ->
          bracket (openSocket address) S.close $ \socket -> do
            Socket.sendAll socket request
            let pull = do
                  final <- readIORef status
                  when (final == Just 404) (void (tryPutMVar parsingHeaders ()))
                  Socket.recv socket 128
            receiveResponse pull (pure False)
        transport = scriptedTransport
          { readPeer = Just fetch
          , publishRead = Just (\input -> publish queue 1 input >>= check "one REST publication")
          }
        request = "GET /v2/orders/10000000-0000-4000-8000-000000000001 HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"
        get number epoch = Reading number epoch "GET"
          "/v2/orders/10000000-0000-4000-8000-000000000001" (seconds 30)
        authorize epoch now afterAck =
          [ Turn now [Event (Upgraded epoch)] [InPhase Authorizing, Sending epoch (now + seconds 5) authIn]
          , Turn now [Event (Received epoch authOK)] [InPhase Subscribing, Sending epoch (now + seconds 5) listenIn]
          , Turn now [Event (Received epoch ack)] (InPhase Subscribed : afterAck)
          ]
        (activeEpoch, subscribedAt, obsolete) = case scenario of
          "new-generation" -> (1, 0,
            [Turn (seconds 1) [Event (Received 1 (trade "unknown-event" baseline []))] []])
          "new-epoch" -> (2, seconds 2,
            [ Turn (seconds 1) [Event (Lost 1 TransportLost)] [SawGap TransportLost, Closing 1, InPhase Backoff]
            , Turn (seconds 2) [] [InPhase Connecting, Opening 2 (seconds 7)]
            ] ++ authorize 2 (seconds 2) [])
          _ -> (1, 0, [])
        expire = Peer (readMVar parsingHeaders >> pure (Received activeEpoch ack))
        client = do
          final <- runWithTransport transport (const id) [a] $
            authorize 1 0 [get 1 1] ++ obsolete ++
            [ Turn (subscribedAt + seconds 20) [] [Pinging activeEpoch 1 (subscribedAt + seconds 25)]
            , Turn (subscribedAt + seconds 21) [Event (Pong activeEpoch 1 (subscribedAt + seconds 21))] []
            ] ++ if scenario == "current"
              then [Turn (seconds 30) [expire] [Closing 1, InPhase (Stopped Unresolved)]]
              else [Turn (seconds 30) [expire] [get 2 activeEpoch],
                    Turn (seconds 30) [Peer (takeMessage queue)] []]
          check ("stalled final 404 " ++ scenario) $
            if scenario == "current"
              then phase final == Stopped Unresolved && readCount final == 1
                   && map blocked (orders final) == [True] && map freshness (orders final) == [Uncertain]
              else recovered final && readCount final == 2 && map blocked (orders final) == [False]
                   && map finalView (orders final) == [Just (View "filled" "0.3000" (Present "12.3400") t3)]
        serve action = acceptPeer listener $ \socket -> do
          actual <- readHeader socket request
          check "exact stalled 404 GET" (actual == request)
          action socket
        server = do
          serve $ \socket -> Socket.sendAll socket "HTTP/1.1 404 Not Found\r\n" >> expectEof socket
          when (scenario /= "current") (serve (\socket -> Socket.sendAll socket (result finalA)))
    finished <- timeout (seconds 5) (concurrently_ client server)
    check ("stalled 404 fixture completed " ++ scenario) (finished == Just ())
    extra <- timeout 10000 (S.accept listener)
    case extra of
      Just (socket, _) -> S.close socket >> fail "extra loopback GET after stalled 404"
      Nothing -> pure ()

refusedUpgrades :: IO ()
refusedUpgrades = forM_ cases $ \(wire, reason) ->
  withListener $ \listener address -> do
    queue <- mailbox
    let open epoch _ = Just $ bracket (openSocket address) S.close $ \socket -> do
          Socket.sendAll socket requestUpgrade
          upgradeInput epoch (Socket.recv socket)
        adapter = scriptedTransport {openPeer = open, peerMailbox = Just queue}
        client = do
          final <- runWithTransport adapter (const id) [a]
            [Turn 0 [WireMessage] [Closing 1, InPhase (Stopped reason)]]
          check "wire refusal terminates without a read or a reconnect" $
            currentEpoch final == 1 && readCount final == 0 && phase final == Stopped reason
        server = do
          acceptPeer listener $ \socket -> do
            request <- readHeader socket requestUpgrade
            check "exact refused upgrade request" (request == requestUpgrade)
            Socket.sendAll socket wire
            expectEof socket
          unexpected <- timeout 10000 (S.accept listener)
          case unexpected of
            Just (socket, _) -> S.close socket >> fail "retried a terminal wire upgrade"
            Nothing -> pure ()
    finished <- timeout (seconds 3) (concurrently_ client server)
    check "wire refusal fixture completed" (finished == Just ())
  where
    cases =
      [ ("HTTP/1.1 103 Early Hints\r\n\r\nHTTP/1.1 429 Rate limit\r\n\r\n", QuotaStopped)
      , ("HTTP/1.1 403 Refused\r\n\r\n", UpgradeRefused)
      ]

readPeerSafely :: Mailbox -> Epoch -> IO () -> IO ()
readPeerSafely inbox epoch action = action `catch` failed
  where
    failed :: IOException -> IO ()
    failed _ = publish inbox epoch (Lost epoch TransportLost) >> pure ()

pump :: Mailbox -> IORef (Maybe (Epoch, Int)) -> TVar Tick -> S.Socket -> Epoch
     -> IO (Either FrameError (PeerMessage, Receiver)) -> IO ()
pump inbox scheduledPing clock socket epoch next = do
  frame <- next
  case frame of
    Left err -> loss (case err of
      EndOfPeer -> TransportLost
      FrameLimit -> ResourceBreach
      FrameProtocol -> ProtocolGap)
    Right (msg, continuation) -> case msg of
      PeerClose -> loss TransportLost
      PeerPing payload -> sendMaskedFrame socket 10 payload >> continue continuation
      PeerPong payload -> do
        current <- readIORef scheduledPing
        case current of
          Just (owner, token) | owner == epoch, payload == C.pack (show token) -> do
            publishPong inbox clock epoch token
            continue continuation
          _ -> continue continuation
      JsonMessage raw -> send (Received epoch raw) continuation
  where
    loss gap = publish inbox epoch (Lost epoch gap) >> pure ()
    continue = pump inbox scheduledPing clock socket epoch . nextPeer
    send input continuation = do
      accepted <- publish inbox epoch input
      when accepted (continue continuation)

withListener :: (S.Socket -> S.SockAddr -> IO ()) -> IO ()
withListener action = S.withSocketsDo $
  bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \server -> do
    S.bind server (S.SockAddrInet 0 (S.tupleToHostAddress (127,0,0,1)))
    S.listen server 1
    S.getSocketName server >>= action server

openSocket :: S.SockAddr -> IO S.Socket
openSocket address =
  bracketOnError (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \socket ->
    S.connect socket address >> pure socket

acceptPeer :: S.Socket -> (S.Socket -> IO ()) -> IO ()
acceptPeer server = bracket (fst <$> S.accept server) S.close

readHeader :: S.Socket -> B.ByteString -> IO B.ByteString
readHeader socket expected = go B.empty
  where
    go prefix
      | "\r\n\r\n" `B.isSuffixOf` prefix = pure prefix
      | B.length prefix >= B.length expected = fail "loopback request exceeded approved header"
      | otherwise = takeExact socket 1 >>= go . (prefix <>)

expectEof :: S.Socket -> IO ()
expectEof socket = Socket.recv socket 1 >>= check "no further loopback request bytes" . B.null

testMask :: B.ByteString
testMask = "\x19\xaf\x01\x6b"

maskBytes :: B.ByteString -> B.ByteString
maskBytes = B.pack . zipWith xor (cycle (B.unpack testMask)) . B.unpack

sendMasked :: S.Socket -> B.ByteString -> IO ()
sendMasked socket = sendMaskedFrame socket 1

sendMaskedFrame :: S.Socket -> Int -> B.ByteString -> IO ()
sendMaskedFrame socket opcode payload = Socket.sendAll socket
  (B.pack [128 .|. fromIntegral opcode, 128 .|. fromIntegral (B.length payload)] <> testMask <> maskBytes payload)

requireMasked :: S.Socket -> B.ByteString -> IO ()
requireMasked socket = requireMaskedFrame socket 1

requireMaskedFrame :: S.Socket -> Int -> B.ByteString -> IO ()
requireMaskedFrame socket opcode expected = do
  header <- takeExact socket 6
  check "masked synthetic control header" $
    header == B.pack [128 .|. fromIntegral opcode, 128 .|. fromIntegral (B.length expected)] <> testMask
  bytes <- takeExact socket (B.length expected)
  check "exact outbound JSON at peer" (maskBytes bytes == expected)

takeExact :: S.Socket -> Int -> IO B.ByteString
takeExact socket n = go n []
  where
    go 0 chunks = pure (B.concat (reverse chunks))
    go left chunks = do
      bytes <- Socket.recv socket left
      if B.null bytes then fail "unexpected loopback EOF"
      else go (left - B.length bytes) (bytes : chunks)

-- A stalled one-shot response is cancelled and joined under the same
-- deadline wrapper used by both the published reader and replay.
cancellation :: IO ()
cancellation = do
  running <- newEmptyMVar
  pending <- newEmptyMVar
  joined <- newEmptyMVar
  let fetch job status = fixtureRead job status (putMVar running () >> takeMVar pending) (pure False)
        `finally` putMVar joined ()
      transport = scriptedTransport {readPeer = Just fetch}
      request = Reading 1 1 "GET" "/v2/orders/10000000-0000-4000-8000-000000000001" (seconds 30)
  resultValue <- runWithTransport transport (const id) [a]
    [ Turn 0 [Event (Upgraded 1)] [InPhase Authorizing, Sending 1 (seconds 5) authIn]
    , Turn 0 [Event (Received 1 authOK)] [InPhase Subscribing, Sending 1 (seconds 5) listenIn]
    , Turn 0 [Event (Received 1 ack)] [InPhase Subscribed, request]
    , Turn 0 [Peer (takeMVar running >> pure StopCaller)]
        [Closing 1, Canceling 1, InPhase (Stopped Cancelled)]
    ]
  ended <- timeout (seconds 1) (takeMVar joined)
  check "coordinator joins cancelled read without a late result" $
    ended == Just () && phase resultValue == Stopped Cancelled

writeCancellation :: IO ()
writeCancellation = do
  started <- newEmptyMVar
  stalled <- newEmptyMVar
  released <- newEmptyMVar
  let transport = scriptedTransport
        { sendPeer = \_ _ _ -> pure (Pending ((putMVar started () >> takeMVar stalled)
                                              `finally` putMVar released ())) }
  final <- runWithTransport transport (const id) [a]
    [ Turn 0 [Event (Upgraded 1)] [InPhase Authorizing, Sending 1 (seconds 5) authIn]
    , Turn 0 [Peer (takeMVar started >> pure StopCaller)] [Closing 1, InPhase (Stopped Cancelled)]
    ]
  ended <- timeout (seconds 1) (takeMVar released)
  check "stop interrupts pending control write and joins writer" $
    phase final == Stopped Cancelled && ended == Just ()
-- Publish each early reply before its corresponding write starts, then let
-- the write finish before reading either item from the shared mailbox.
controlOrder :: IO ()
controlOrder = forM_ [Nothing, Just Authorizing, Just Subscribing] $ \early -> do
  queue <- mailbox
  authSent <- newEmptyMVar
  listenSent <- newEmptyMVar
  let transport = scriptedTransport
        { peerMailbox = Just queue
        , sendPeer = \_ _ raw -> pure (Pending (putMVar (if raw == authIn then authSent else listenSent) ()))
        }
      enqueue bytes = publish queue 1 (Received 1 bytes) >>= check "control reply queued"
      upgradeEvent
        | early == Just Authorizing = Peer (enqueue authOK >> pure (Upgraded 1))
        | otherwise = Event (Upgraded 1)
      authReply = Peer $ do
        readMVar authSent
        enqueue authOK
        accepted <- takeMessage queue
        when (early == Just Subscribing) (enqueue ack)
        pure accepted
      listenReply = Peer (readMVar listenSent >> enqueue ack >> takeMessage queue)
      reject = [Closing 1, InPhase (Stopped ProtocolRefused)]
      get = Reading 1 1 "GET" "/v2/orders/10000000-0000-4000-8000-000000000001" (seconds 30)
      turns =
        [Turn 0 [upgradeEvent] [InPhase Authorizing, Sending 1 (seconds 5) authIn]] ++
        if early == Just Authorizing
          then [Turn 0 [AwaitWrite, WireMessage, WireMessage] reject]
          else [Turn 0 [AwaitWrite, WireMessage, authReply]
                  [InPhase Subscribing, Sending 1 (seconds 5) listenIn]] ++
               if early == Just Subscribing
                 then [Turn 0 [AwaitWrite, WireMessage, WireMessage] reject]
                 else [Turn 0 [AwaitWrite, WireMessage, listenReply] [InPhase Subscribed, get],
                       Turn 0 [Answer 1 (result baseline)] []]
  final <- runWithTransport transport (const id) [a] turns
  check ("control write ordering " ++ show early) $
    case early of
      Nothing -> phase final == Subscribed && readCount final == 1 && recovered final
      Just _ -> phase final == Stopped ProtocolRefused && readCount final == 0


-- A reconnect can start auth while the old GET still owns its slot.
-- Have retirement collect the control marker and reply in mailbox order.
writeDuringRetirement :: IO ()
writeDuringRetirement = do
  queue <- mailbox
  stalled <- newEmptyMVar
  sampled <- newIORef False
  allowAuthWrite <- newEmptyMVar
  let transport = scriptedTransport
        { peerMailbox = Just queue
        , sendPeer = \epoch _ raw -> pure $
            if epoch == 1 then Wrote else Pending (when (raw == authIn) (takeMVar allowAuthWrite))
        , readPeer = Just (\_ _ -> takeMVar stalled)
        , peerDrain = do
            alreadySampled <- atomicModifyIORef' sampled (\previous -> (True, previous))
            if not alreadySampled then pure []
              else do
                putMVar allowAuthWrite ()
                marker <- takeMessage queue
                _ <- publish queue 2 (Received 2 authOK)
                reply <- takeMessage queue
                pure [marker, reply]
        }
      get number epoch = Reading number epoch "GET"
        "/v2/orders/10000000-0000-4000-8000-000000000001" (seconds 30)
  final <- runWithTransport transport (const id) [a]
    [ Turn 0 [Event (Upgraded 1)] [InPhase Authorizing, Sending 1 (seconds 5) authIn]
    , Turn 0 [WireMessage, Event (Received 1 authOK)] [InPhase Subscribing, Sending 1 (seconds 5) listenIn]
    , Turn 0 [WireMessage, Event (Received 1 ack)] [InPhase Subscribed, get 1 1]
    , Turn (seconds 20) [] [Pinging 1 1 (seconds 25)]
    , Turn (seconds 21) [Event (Pong 1 1 (seconds 21))] []
    , Turn (seconds 26) [Event (Lost 1 TransportLost)] [SawGap TransportLost, Closing 1, InPhase Backoff]
    , Turn (seconds 27) [] [InPhase Connecting, Opening 2 (seconds 32)]
    , Turn (seconds 29) [Event (Upgraded 2)] [InPhase Authorizing, Sending 2 (seconds 34) authIn]
    , Turn (seconds 30) [] [InPhase Subscribing, Sending 2 (seconds 35) listenIn]
    , Turn (seconds 30) [WireMessage, Event (Received 2 ack)] [InPhase Subscribed, get 2 2]
    , Turn (seconds 30) [Event StopCaller] [Closing 2, Canceling 2, InPhase (Stopped Cancelled)]
    ]
  check "retirement advances auth on epoch 2 before its next GET" $
    phase final == Stopped Cancelled && currentEpoch final == 2 && readCount final == 2
