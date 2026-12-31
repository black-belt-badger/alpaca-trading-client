module Main (main) where

import Alpaca.Trading.Decimal (decimalText)
import Alpaca.Trading.Paper
import Alpaca.Trading.Paper.Stream
import Alpaca.Trading.TradeUpdates (Snapshot(..))
import Control.Concurrent (threadDelay, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async
import Control.Exception (bracket)
import Control.Monad (unless, forM_)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as L
import qualified Data.Char as Char
import Data.Bits (xor)
import qualified Data.ByteString as Bytes
import Data.IORef
import qualified Network.Socket as S
import qualified Network.TLS as TLS
import qualified Network.WebSockets as WS
import Network.WebSockets.Stream (makeStream)
import System.Environment (getArgs, getExecutablePath)
import System.Process (callProcess, readProcess)
import System.Timeout (timeout)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      binary <- getExecutablePath
      let namespace kind = filter (/= '\n') <$> readProcess "readlink" ["/proc/self/ns/" ++ kind] ""
      net <- namespace "net"
      mnt <- namespace "mnt"
      callProcess "env" ["-i","PATH=/usr/bin:/bin","unshare","-Urnm","--propagation","private",
        "sh","test/namespace.sh",binary,"unused",net,mnt,"ordinary"]
    ["ordinary-peer"] -> do
      checkIsolation
      timeout 125000000 run >>= check "stream suite deadline" . (== Just ())
    _ -> fail "unexpected arguments"

checkIsolation :: IO ()
checkIsolation = do
  devices <- drop 2 . lines <$> readFile "/proc/net/dev"
  check "loopback only" (map (take 1 . words) devices == [["lo:"]])
  readFile "/etc/hosts" >>= check "synthetic origin" . (== "127.0.0.1 paper-api.alpaca.markets\n")

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

host, auth, ack, partial, filled, stale, event :: B.ByteString
host = "paper-api.alpaca.markets"
auth = "{\"stream\":\"authorization\",\"data\":{\"action\":\"authenticate\",\"status\":\"authorized\"}}"
ack = "{\"stream\":\"listening\",\"data\":{\"streams\":[\"trade_updates\"]}}"
partial = body "partially_filled" "1" "02"
filled = body "filled" "2" "03"
stale = body "partially_filled" "0.5" "01"
event = trade partial "exec1"

body :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
body status qty sec =
  "{\"id\":\"10000000-0000-4000-8000-000000000001\",\"type\":\"limit\",\"time_in_force\":\"day\",\"notional\":null," <>
  "\"status\":\"" <> status <> "\",\"filled_qty\":\"" <> qty <> "\",\"filled_avg_price\":\"12.50\"," <>
  "\"updated_at\":\"2026-01-02T03:04:" <> sec <> "Z\"}"

trade :: B.ByteString -> B.ByteString -> B.ByteString
trade order ident =
  "{\"stream\":\"trade_updates\",\"data\":{\"event\":\"partial_fill\",\"order\":" <> order <>
  ",\"timestamp\":\"2026-01-02T03:04:02Z\"," <> executionField <> "\"qty\":\"1\",\"price\":\"12.50\"}}"
  where
    executionField | B.null ident = ""
                   | otherwise = "\"execution_id\":\"" <> ident <> "\","

type Peer = (TLS.Context -> IO ()) -> IO ()

serve :: S.Socket -> TLS.ServerParams -> Peer
serve listener params action = bracket (fst <$> S.accept listener) S.close $ \socket -> do
  ctx <- TLS.contextNew socket params
  TLS.handshake ctx
  TLS.getClientSNI ctx >>= check "paper SNI" . (== Just (B.unpack host))
  action ctx

subscribe :: Peer -> B.ByteString -> (WS.Connection -> IO ()) -> IO ()
subscribe peer reply action = subscribeWithTLS peer reply (const action)

subscribeWithTLS :: Peer -> B.ByteString -> (TLS.Context -> WS.Connection -> IO ()) -> IO ()
subscribeWithTLS peer reply action = peer $ \ctx -> do
  let readBlock = do
        chunk <- TLS.recvData ctx
        pure (if B.null chunk then Nothing else Just chunk)
  stream <- makeStream readBlock (mapM_ (TLS.sendData ctx))
  pending <- WS.makePendingConnectionFromStream stream WS.defaultConnectionOptions
  let request = WS.pendingRequest pending
  check "paper path and host" (WS.requestPath request == "/stream" &&
    lookup "Host" (WS.requestHeaders request) == Just host)
  ws <- WS.acceptRequest pending
  WS.receiveData ws >>= check "auth" . (== ("{\"action\":\"auth\",\"key\":\"fixture-key\",\"secret\":\"fixture-secret\"}" :: B.ByteString))
  WS.sendBinaryData ws auth
  WS.receiveData ws >>= check "listen" . (== ("{\"action\":\"listen\",\"data\":{\"streams\":[\"trade_updates\"]}}" :: B.ByteString))
  WS.sendBinaryData ws reply
  action ctx ws

rest :: Peer -> B.ByteString -> B.ByteString -> IO ()
rest peer code payload = peer $ \ctx -> do
  let expected = "GET /v2/orders/10000000-0000-4000-8000-000000000001 HTTP/1.1\r\nHost: " <> host <>
        "\r\nConnection: close\r\nAccept-Encoding: identity\r\nAPCA-API-KEY-ID: fixture-key\r\nAPCA-API-SECRET-KEY: fixture-secret\r\n\r\n"
      collect wanted = unless (B.null wanted) $ do
        bytes <- TLS.recvData ctx
        check "recovery GET" (not (B.null bytes) && bytes `B.isPrefixOf` wanted)
        collect (B.drop (B.length bytes) wanted)
  collect expected
  TLS.sendData ctx . L.fromStrict $ "HTTP/1.1 " <> code <> " Fixture\r\nContent-Length: " <>
    B.pack (show (B.length payload)) <> "\r\n\r\n" <> payload

run :: IO ()
run = do
  credential <- TLS.credentialLoadX509 "leaf" "leaf.key" >>= either fail pure
  let defaults = TLS.defaultParamsServer
      params = defaults{TLS.serverShared=(TLS.serverShared defaults){TLS.sharedCredentials=TLS.Credentials [credential]}}
  keys <- either (const (fail "fixture credentials")) pure (paperCredentials "fixture-key" "fixture-secret")
  bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \listener -> do
    S.bind listener (S.SockAddrInet 443 (S.tupleToHostAddress (127,0,0,1)))
    S.listen listener 8
    let peer = serve listener params
        watch = watchPaperOrder keys "10000000-0000-4000-8000-000000000001"
        unexpected _ = fail "unexpected callback"
        quiet = do
          extra <- timeout 20000 (S.accept listener)
          case extra of
            Nothing -> pure ()
            Just (sock,_) -> S.close sock >> fail "extra connection"
        dropped = subscribe peer ack $ \ws ->
          mapM_ (WS.sendBinaryData ws) [trade partial "", event, event, trade stale "exec0"]
    watchPaperOrder keys "invalid" unexpected >>= check "invalid UUID" . (== UncertainOrder InvalidOrder)
    quiet
    -- Retain the challenge response, but omit a mandatory upgrade field.
    forM_ ["upgrade:", "connection:"] $ \field -> do
      (result,()) <- concurrently (watch unexpected) $ peer $ \ctx -> do
        let remove = B.unlines . filter (not . B.isPrefixOf field . B.map Char.toLower) . B.lines
            send bytes = TLS.sendData ctx (L.fromStrict (remove (L.toStrict bytes)))
        stream <- makeStream (Just <$> TLS.recvData ctx) (mapM_ send)
        pending <- WS.makePendingConnectionFromStream stream WS.defaultConnectionOptions
        _ <- WS.acceptRequest pending
        TLS.recvData ctx >>= check "no auth before valid upgrade" . B.null
      check "incomplete upgrade" (result == UncertainOrder ConnectionFailed)
      quiet
    putStrLn "PASS missing upgrade fields stop before authorization"
    let (prefix,suffix) = B.breakSubstring "000000000001" filled
        other = prefix <> "000000000002" <> B.drop 12 suffix
        conflict = B.dropEnd 1 filled <> ",\"filled_qty\":\"0\"}"
        escaped = B.dropEnd 1 filled <> ",\"filled_\\u0071ty\":\"0\"}"
    forM_ [("200",filled),("503","{}"),("200",stale),("200",other),("200","{}"),
           ("200",conflict),("200",escaped)] $ \(code,payload) -> do
      observed <- newIORef []
      let notify x = modifyIORef' observed (decimalText (snapshotQuantity x) :) >> pure Continue
      (result,()) <- concurrently (watch notify) $ do
        dropped
        subscribe peer ack (const (rest peer code payload))
      readIORef observed >>= check "one partial despite duplicate and late events" . (== ["1"])
      if payload == filled then case result of
        RecoveredSnapshotOnly x -> check "REST snapshot" (snapshotStatus x == "filled" && decimalText (snapshotQuantity x) == "2")
        _ -> fail "expected REST recovery"
      else check "uncertain after failed or stale GET" (result == UncertainOrder RecoveryFailed)
      quiet
    putStrLn "PASS fixed paper TLS, binary duplicate and late updates, one reconnect, one GET, failed, stale and duplicate-key recovery"
    forM_ ["{", B.replicate 65537 'x'] $ \bad -> do
      (result,()) <- concurrently (watch unexpected) (subscribe peer ack (\ws -> WS.sendBinaryData ws bad))
      check "invalid frame must not reconnect" (result == UncertainOrder InvalidUpdate)
      quiet
    -- A valid order payload must not reach the callback in a frame
    -- carrying reserved flags or a server mask. Split the frame header.
    let bytes = B.length event
        len = [fromIntegral (bytes `div` 256), fromIntegral bytes]
        packet first second mask = L.pack ([first,second] ++ len ++ mask) <> L.fromStrict event
    check "fixture length" (bytes >= 126 && bytes < 65536)
    let invalidFrames = [ L.pack [0x88,3,3,232,255], L.pack [0x80,0]
                        , packet 0xc2 126 [], packet 0x82 254 [0,0,0,0]
                        , L.pack [0x83,1], L.pack [0x09,1], L.pack [0x88,1] ]
    forM_ invalidFrames $ \bad -> do
      (protocol,()) <- concurrently (watch unexpected) $
        subscribeWithTLS peer ack (\ctx _ -> TLS.sendData ctx bad)
      check "invalid frame must stop" (protocol == UncertainOrder InvalidUpdate)
      quiet
    forM_ [999,1004,1005,1006,1015,2001,5000,5001,65535 :: Int] $ \code -> do
      (result,()) <- concurrently (watch unexpected) $
        subscribeWithTLS peer ack $ \ctx _ -> do
          TLS.sendData ctx (L.pack [0x88,2,fromIntegral (code `div` 256),fromIntegral code])
          TLS.recvData ctx >>= check "no invalid close reply" . B.null
      check "invalid close status" (result == UncertainOrder InvalidUpdate)
      quiet
    putStrLn "PASS invalid close statuses stop without an echo"
    (valid,()) <- concurrently (watch (const (pure Stop))) $
      subscribeWithTLS peer ack $ \ctx _ -> do
        let (first,restBytes) = L.splitAt 1 (packet 0x82 126 [])
        TLS.sendData ctx first
        TLS.sendData ctx restBytes
    check "split header" (valid == Stopped)
    quiet
    (fragmented,()) <- concurrently (watch (const (pure Stop))) $
      subscribeWithTLS peer ack $ \ctx _ -> do
        let (begin,end) = B.splitAt 1 event
            remaining = B.length end
        TLS.sendData ctx (L.pack [2,1] <> L.fromStrict begin <>
          L.pack [128,126,fromIntegral (remaining `div` 256),fromIntegral remaining] <> L.fromStrict end)
    check "fragmented binary" (fragmented == Stopped)
    quiet
    putStrLn "PASS split header, fragmentation, reserved opcode before EOF, invalid close reason, malformed JSON, invalid continuation, masked, reserved and oversized frames"
    (gateway,()) <- concurrently (watch unexpected) $ do
      subscribeWithTLS peer ack $ \ctx _ -> do
        TLS.sendData ctx (L.pack [0x88,2,3,246])
        let collect acc
              | B.length acc >= 8 = pure (Bytes.unpack acc)
              | otherwise = do
                  chunk <- TLS.recvData ctx
                  check "missing close echo" (not (B.null chunk))
                  collect (acc <> chunk)
        response <- collect B.empty
        case response of
          [0x88,0x82,a,b,_,_,x,y] -> check "gateway close reply" ([xor a x,xor b y] == [3,246])
          _ -> fail "expected a masked gateway close"
      subscribe peer ack (const (rest peer "200" filled))
    case gateway of
      RecoveredSnapshotOnly x -> check "gateway recovery" (snapshotStatus x == "filled")
      _ -> fail "expected recovery after gateway close"
    quiet
    putStrLn "PASS gateway close 1014 preserved and reconciled"
    let denied = subscribe peer "{\"stream\":\"listening\",\"data\":{\"streams\":[]}}" (const (pure ()))
    forM_ [denied, dropped >> denied] $ \scenario -> do
      (result,()) <- concurrently (watch (const (pure Continue))) scenario
      check "ack required before observing or recovering" (result == UncertainOrder SubscriptionFailed)
      quiet
    (lost,()) <- concurrently (watch (const (pure Continue))) (dropped >> peer (const (pure ())))
    check "second disconnect ends the run" (lost == UncertainOrder ConnectionFailed)
    quiet
    (withoutId,()) <- concurrently (watch (const (pure Stop))) (subscribe peer ack (\ws -> WS.sendBinaryData ws (trade partial "")))
    check "snapshot without execution ID" (withoutId == Stopped)
    quiet
    putStrLn "PASS cumulative fill without execution ID"
    (stopped,()) <- concurrently (watch (const (pure Stop))) (subscribe peer ack (\ws -> WS.sendBinaryData ws event))
    check "callback stop" (stopped == Stopped)
    quiet
    ready <- newEmptyMVar
    withAsync (watch (\_ -> putMVar ready () >> pure Continue)) $ \worker ->
      subscribe peer ack $ \ws -> do
        WS.sendBinaryData ws event
        takeMVar ready
        cancel worker
        waitCatch worker >>= check "caller cancellation" . either (const True) (const False)
    quiet
    -- Cancel while the recovery GET is waiting for its response.
    withAsync (watch (const (pure Continue))) $ \worker -> do
      dropped
      subscribe peer ack $ \_ -> peer $ \ctx -> do
        TLS.recvData ctx >>= check "recovery started" . B.isPrefixOf "GET /v2/orders/"
        cancel worker
        waitCatch worker >>= check "cancel recovery" . either (const True) (const False)
    quiet
    putStrLn "PASS subscription refusal, second loss, callback stop and cancellation during stream and recovery"

    -- Keep the first socket open. Its last receive starts at about 75 s,
    -- so the 90 s connection deadline wins over the 30 s idle timeout.
    (timed,()) <- concurrently (watch (const (pure Continue))) $
      subscribe peer ack $ \ws -> do
        forM_ [1..5 :: Int] $ \_ -> threadDelay 15000000 >> WS.sendBinaryData ws event
        subscribe peer ack (const (rest peer "200" stale))
    check "deadline recovery must retain the newer observed snapshot"
      (timed == UncertainOrder RecoveryFailed)
    quiet
    putStrLn "PASS connection deadline during pending receive triggers bounded recovery and rejects stale REST"
