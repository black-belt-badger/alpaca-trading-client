module Main (main) where

import Alpaca.Trading.OrderLifecycle
import Alpaca.Trading.Paper
import Alpaca.Trading.Paper.Submit
import Changes (runChanges)
import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async
import Control.Exception (bracket)
import Control.Monad (unless, forM_)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as L
import qualified Network.Socket as S
import qualified Network.TLS as TLS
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
      timeout 60000000 run >>= check "submit suite deadline" . (== Just ())
    _ -> fail "unexpected arguments"

checkIsolation :: IO ()
checkIsolation = do
  devices <- drop 2 . lines <$> readFile "/proc/net/dev"
  check "loopback only" (map (take 1 . words) devices == [["lo:"]])
  readFile "/etc/hosts" >>= check "synthetic origin" . (== "127.0.0.1 paper-api.alpaca.markets\n")

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

host :: B.ByteString
host = "paper-api.alpaca.markets"
type Peer = (TLS.Context -> IO ()) -> IO ()

serve :: S.Socket -> TLS.ServerParams -> Peer
serve listener params action = bracket (fst <$> S.accept listener) S.close $ \socket -> do
  ctx <- TLS.contextNew socket params
  TLS.handshake ctx
  TLS.getClientSNI ctx >>= check "paper SNI" . (== Just (B.unpack host))
  action ctx

-- Independent wire expectations frozen in Trading API test/Submission.hs.
request, reply :: B.ByteString
request = "{\"symbol\":\"FIXTURE-A\",\"qty\":\"10\",\"limit_price\":\"10.00\",\"side\":\"buy\",\"type\":\"limit\",\"time_in_force\":\"day\",\"order_class\":\"simple\",\"extended_hours\":false,\"client_order_id\":\"fixture-submit\"}"
reply = "{\"id\":\"00000000-0000-4000-8000-000000000002\",\"client_order_id\":\"fixture-submit\",\"symbol\":\"FIXTURE-A\",\"asset_class\":\"us_equity\",\"qty\":\"10\",\"limit_price\":\"10.00\",\"side\":\"buy\",\"type\":\"limit\",\"time_in_force\":\"day\",\"order_class\":\"simple\",\"extended_hours\":false,\"notional\":null,\"status\":\"new\",\"filled_qty\":\"0\",\"filled_avg_price\":null,\"updated_at\":\"2026-01-02T03:04:01Z\"}"

post, recovery :: B.ByteString
post = "POST /v2/orders" <> common <> "Content-Type: application/json\r\nContent-Length: " <>
  B.pack (show (B.length request)) <> "\r\n\r\n" <> request
recovery = "GET /v2/orders:by_client_order_id?client_order_id=fixture-submit" <> common <> "\r\n"

common :: B.ByteString
common = " HTTP/1.1\r\nHost: paper-api.alpaca.markets\r\nConnection: close\r\nAccept-Encoding: identity\r\n" <>
  "APCA-API-KEY-ID: fixture-key\r\nAPCA-API-SECRET-KEY: fixture-secret\r\n"

expect :: TLS.Context -> B.ByteString -> IO ()
expect ctx wanted = unless (B.null wanted) $ do
  bytes <- TLS.recvData ctx
  check "unexpected paper request" (not (B.null bytes) && bytes `B.isPrefixOf` wanted)
  expect ctx (B.drop (B.length bytes) wanted)

respond :: B.ByteString -> B.ByteString -> B.ByteString
respond code payload = "HTTP/1.1 " <> code <> " Fixture\r\nContent-Length: " <>
  B.pack (show (B.length payload)) <> "\r\n\r\n" <> payload

run :: IO ()
run = do
  credential <- TLS.credentialLoadX509 "leaf" "leaf.key" >>= either fail pure
  let defaults = TLS.defaultParamsServer
      params = defaults{TLS.serverShared=(TLS.serverShared defaults){TLS.sharedCredentials=TLS.Credentials [credential]}}
  keys <- either (const (fail "fixture credentials")) pure (paperCredentials "fixture-key" "fixture-secret")
  buy <- either (fail . show) pure (prepareDayLimitBuy (SubmitLimit "fixture-submit" (Terms "FIXTURE-A" 10 1000)))
  submitPaper keys buy >>= check "no listener" . (== SubmissionNotSent)
  bracket (S.socket S.AF_INET S.Stream S.defaultProtocol) S.close $ \listener -> do
    S.bind listener (S.SockAddrInet 443 (S.tupleToHostAddress (127,0,0,1)))
    S.listen listener 8
    let peer = serve listener params
        quiet = do
          extra <- timeout 50000 (S.accept listener)
          case extra of
            Nothing -> pure ()
            Just (sock,_) -> S.close sock >> fail "extra connection"
        step wanted bytes = peer $ \ctx -> do
          expect ctx wanted
          unless (B.null bytes) (TLS.sendData ctx (L.fromStrict bytes))
        accepted = respond "200" reply
        denied = respond "403" "{\"code\":40310000,\"message\":\"insufficient buying power\"}"
        changed = B.concatMap (\c -> if c == 'A' then "B" else B.singleton c) reply
        otherId = B.concatMap (\c -> if c == 'x' then "y" else B.singleton c) reply
        dropped = step post ""
    let submit = submitPaper keys buy
        verify label script matches = do
          (outcome,()) <- concurrently submit script
          check label (matches outcome)
          quiet
        confirmed source (Observed via uid obs) = via == source &&
          uid == "00000000-0000-4000-8000-000000000002" &&
          observedStatus obs == New && cumulativeFill obs == 0
        confirmed _ _ = False
        uncertain = (== SubmissionUnresolved)
    verify "direct" (step post accepted) (confirmed FromSubmission)
    verify "lost POST reply" (dropped >> step recovery accepted) (confirmed FromLookup)
    verify "definitive rejection" (step post denied) (== SubmissionDenied)
    forM_ ["",respond "404" "{}",denied,respond "500" "{}",respond "200" changed,
            respond "200" otherId,respond "200" "{}", B.init accepted] $ \bad ->
      verify "failed lookup" (dropped >> step recovery bad) uncertain
    let duplicate = respond "403" "{\"code\":40310000,\"message\":\"client_order_id must be unique\"}"
    forM_ [duplicate,respond "200" changed,respond "403" "{}",respond "422" "{}",respond "500" "{}"] $ \bad ->
      verify "ambiguous acknowledgement" (step post bad >> step recovery accepted) (confirmed FromLookup)
    forM_ [respond "429" "{}", respond "307" "{}", "HTTP/1.1 503 Busy\r\nRetry-After: 30\r\n\r\n",
           "HTTP/1.1 200 OK\r\nX-RateLimit-Remaining: 0\r\nContent-Length: 2\r\n\r\n{}"] $ \stop ->
      verify "no followup allowed" (step post stop) uncertain
    forM_ ["200","403","422","500","503"] $ \code -> do
      let truncated = B.init (respond code "{}")
          ambiguous = "HTTP/1.1 " <> code <> " Fixture\r\nContent-Length: 2\r\nContent-Length: 1\r\n\r\n{}"
      verify "truncated submission reply" (step post truncated) uncertain
      verify "conflicting lengths" (step post ambiguous) uncertain
    forM_ [False,True] $ \afterDrop -> do
      sent <- newEmptyMVar
      -- Keep the peer open while cancelling the caller.
      hold <- newEmptyMVar
      let pause = peer $ \ctx -> do
            expect ctx (if afterDrop then recovery else post)
            putMVar sent ()
            takeMVar hold
      withAsync (if afterDrop then dropped >> pause else pause) $ \_ ->
        withAsync submit $ \worker -> do
          takeMVar sent
          cancel worker
          waitCatch worker >>= check "cancel" . either (const True) (const False)
      quiet
    runChanges keys buy common step respond quiet
    putStrLn "PASS one POST, exact recovery GET, direct observation, rejection, uncertainty, throttling and cancellation"
