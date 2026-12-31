-- Internal synthetic peers shared by the installed walkthrough and deadline tests.
module Alpaca.Trading.Paper.Offline.Loopback
  ( Recovery(..), check, upgradeReply, requestUpgrade, isolated, simpleFrame, loopback
  , readPeerSafely, withListener, openSocket, acceptPeer, readHeader, expectEof
  ) where

import Alpaca.Trading.Decimal (decimalText)
import Data.Foldable (toList)
import Data.Text (Text)
import Alpaca.Trading.Paper.Offline.Driver
import Alpaca.Trading.Paper.Offline.Orders (Freshness(RestConfirmed, Uncertain), Signature(..), executions, freshness)
import Alpaca.Trading.Paper.Offline.PeerWire
import Alpaca.Trading.Paper.Offline.Replay
import Alpaca.Trading.Paper.Offline.Session
import Alpaca.Trading.Read (Presence(..))
import Alpaca.Trading.TradeUpdates (FillKind(PartialFill))
import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, writeTVar)
import Control.Concurrent.Async (async, cancel, concurrently, concurrently_)
import Control.Exception (IOException, bracket, bracketOnError, catch, finally)
import Control.Monad (unless, when)
import Data.Bits ((.|.), xor)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text.Encoding (encodeUtf8)
import qualified Network.Socket as S
import qualified Network.Socket.ByteString as Socket
import System.Timeout (timeout)

-- | Results from the one partial fill observed on the stream and the
-- later REST snapshot. Missing executions are never synthesized.
data Recovery = Recovery
  { observedQuantity :: Text
  , confirmedStatus :: Text
  , confirmedQuantity :: Text
  , confirmedAverage :: Text
  , orderReads :: Int
  } deriving (Eq, Show)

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

isolated :: IO ()
isolated = do
  devices <- map (filter (/= ' ') . takeWhile (/= ':')) . drop 2 . lines <$> readFile "/proc/net/dev"
  routes <- map words . drop 1 . lines <$> readFile "/proc/net/route"
  routes6 <- map words . lines <$> readFile "/proc/net/ipv6_route"
  check "loopback-only test namespace" (devices == ["lo"] &&
    all (\route -> take 1 route == ["lo"]) routes &&
    all (\route -> not (null route) && last route == "lo") routes6)

simpleFrame :: Bool -> Int -> B.ByteString -> B.ByteString
simpleFrame final op bytes = B.pack (fromIntegral (if final then op .|. 128 else op) : len) <> bytes
  where
    n = B.length bytes
    len
      | n < 126 = [fromIntegral n]
      | n < 65536 = [126, fromIntegral (n `div` 256), fromIntegral n]
      | otherwise = [127, 0, 0, 0, 0, 0, fromIntegral (n `div` 65536), fromIntegral (n `div` 256), fromIntegral n]

-- One reader per socket feeds the same managed driver used by scripted
-- replay. Two listeners serve exactly two upgrades and two REST requests.
loopback :: Bool -> IO Recovery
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
          case orders final of
            [order] | [(ident, Signature PartialFill _ observed _)] <- toList (executions order)
                    , ident == "wire-execution"
                    , Just (View status quantity (Present average) _) <- finalView order ->
                pure (Recovery (decimalText observed) status quantity average (readCount final))
            _ -> fail "expected exactly one observed partial fill"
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
    fst <$> concurrently run (concurrently_ streamPlans restPlans)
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

withListener :: (S.Socket -> S.SockAddr -> IO a) -> IO a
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
