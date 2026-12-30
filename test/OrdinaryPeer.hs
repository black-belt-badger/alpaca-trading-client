module OrdinaryPeer (runOrdinary) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as L
import Data.IORef
import GHC.Conc (threadWaitRead)
import Network.Socket
import qualified Network.Socket.ByteString as Net
import qualified Network.TLS as TLS
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.IO
import System.Process
import System.Timeout (timeout)

-- Independent wire fixtures. Do not derive these from the client's encoders.
targets :: [B.ByteString]
targets =
  [ "account"
  , "clock"
  , "assets"
  , "assets/AB%2FCD"
  , "positions"
  , "positions/Q.X"
  , "orders"
  , "orders/21212121-3456-789a-bcde-ffabccddeeff?nested=false"
  , "orders:by_client_order_id?client_order_id=mark%2B%20%25%3D%CE%BB%26"
  , "orders:by_client_order_id?client_order_id=test%252Fcase"
  , "orders:by_client_order_id?client_order_id=x"
  , "orders:by_client_order_id?client_order_id=" <> B.replicate 128 'x'
  , "orders/21212121-3456-789a-bcde-ffabccddeeff"
  , "orders/21212121-3456-789a-bcde-ffabccddeeff?nested=true"
  , "assets/21212121-3456-789a-bcde-ffabccddeeff"
  , "positions/CD%2FEF"
  , "assets?status=active"
  , "assets?asset_class=crypto"
  , "assets?exchange=ARCA,NYSE"
  , "assets?attributes=ipo,has_options"
  , "assets?status=inactive&asset_class=us_index&exchange=INDEX&attributes=ipo"
  , "orders?status=open"
  , "orders?status=closed"
  , "orders?limit=1"
  , "orders?limit=500"
  , "orders?after=2032-03-04T01%3A02%3A03Z"
  , "orders?until=2032-03-04T02%3A03%3A04Z"
  , "orders?direction=asc"
  , "orders?nested=false"
  , "orders?symbols=AA,A%2BB%20%26%CE%BB"
  , "orders?side=buy"
  , "orders?asset_class=us_equity,crypto"
  , "orders?before_order_id=A%26%3D"
  , "orders?after_order_id=B%25"
  , "orders?status=all&limit=1&after=2032-03-04T01%3A02%3A03Z&until=2032-03-04T02%3A03%3A04Z&direction=desc&nested=true&symbols=AB,CD&side=sell&asset_class=all"
  ]

orderBody :: B.ByteString
orderBody = "{\"type\":\"limit\",\"notional\":null,\"time_in_force\":\"gtc\"}"

bodies :: [B.ByteString]
bodies =
  [ "{\"id\":\"22222222-3333-4444-5555-666666666666\",\"status\":\"SYNTH\",\"equity\":\"432.123\"}"
  , "{\"timestamp\":\"2032-01-03T11:00:00Z\",\"is_open\":true,\"next_open\":\"2032-01-04T10:00:00Z\",\"next_close\":\"2032-01-03T19:00:00Z\"}"
  , "[]"
  , "{\"id\":\"22222222-3333-4444-5555-666666666667\",\"class\":\"crypto\",\"exchange\":\"CRYPTO\",\"symbol\":\"AB/CD\",\"name\":\"Pair\",\"status\":\"inactive\",\"tradable\":false,\"marginable\":false,\"shortable\":false,\"fractionable\":false}"
  , "[]"
  , "{\"asset_id\":\"22222222-3333-4444-5555-666666666668\",\"symbol\":\"Q.X\",\"asset_class\":\"us_equity\",\"exchange\":\"\",\"asset_marginable\":false,\"qty\":\"3\",\"side\":\"short\",\"cost_basis\":\"3\",\"market_value\":\"3\",\"avg_entry_price\":\"1\",\"current_price\":\"1\",\"lastday_price\":\"1\",\"change_today\":\"0\",\"unrealized_pl\":\"0\",\"unrealized_plpc\":\"0\",\"unrealized_intraday_pl\":\"0\",\"unrealized_intraday_plpc\":\"0\"}"
  , "[]"
  , orderBody
  , orderBody
  ]

host :: String
host = "paper-api.alpaca.markets"

ensure :: String -> Bool -> IO ()
ensure label ok = unless ok (fail label)

loopback :: PortNumber -> SockAddr
loopback port = SockAddrInet port (tupleToHostAddress (127,0,0,1))

withListener :: PortNumber -> (Socket -> IO a) -> IO a
withListener port action = bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
  bind sock (loopback port)
  listen sock 8
  action sock

pending :: Socket -> IO Bool
pending sock = withFdSocket sock $ \fd -> do
  ready <- timeout 10000 (threadWaitRead (fromIntegral fd))
  pure (ready == Just ())

quiet :: [Socket] -> IO ()
quiet listeners = mapM pending listeners >>= ensure "extra peer connection" . not . or

canary :: Socket -> IO ()
canary listener = bracket (socket AF_INET Stream defaultProtocol) close $ \probe -> do
  getSocketName listener >>= connect probe
  Net.sendAll probe "probe"
  pending listener >>= ensure "connection counter canary"
  bracket (fst <$> accept listener) close $ \sock -> do
    let receive expected = unless (B.null expected) $ do
          part <- Net.recv sock (B.length expected)
          ensure "sink canary" (not (B.null part) && part `B.isPrefixOf` expected)
          receive (B.drop (B.length part) expected)
    receive "probe"

data Peer = Peer
  { originSocket :: Socket
  , watchedSockets :: [Socket]
  , clientInput :: Handle
  , clientOutput :: Handle
  , completedCases :: IORef Int
  , serverParams :: TLS.ServerParams
  }

exercise :: Peer -> Int -> String -> B.ByteString -> String -> IO ()
exercise peer index mode wire expected = do
  result <- timeout 12000000 $ do
    hPutStrLn (clientInput peer) (show index ++ " " ++ mode)
    bracket (fst <$> accept (originSocket peer)) close $ \sock -> do
      ctx <- TLS.contextNew sock (serverParams peer)
      TLS.handshake ctx
      TLS.getClientSNI ctx >>= ensure "SNI" . (== Just host)
      let wanted = "GET /v2/" <> targets !! index <> " HTTP/1.1\r\nHost: " <> B.pack host
                <> "\r\nConnection: close\r\nAccept-Encoding: identity\r\n"
                <> "APCA-API-KEY-ID: fixture+key\r\nAPCA-API-SECRET-KEY: fixture%secret\r\n\r\n"
          readRequest received = do
            part <- TLS.recvData ctx
            let bytes = received <> part
            ensure "wire mismatch" (not (B.null part) && bytes `B.isPrefixOf` wanted)
            unless (bytes == wanted) (readRequest bytes)
      readRequest B.empty
      TLS.sendData ctx (L.fromStrict wire)
      actual <- hGetLine (clientOutput peer)
      ensure ("case " ++ show index ++ " expected " ++ expected ++ ", got " ++ actual) (actual == expected)
      -- The client closes its connection after the result. Reject an extra request or body.
      TLS.recvData ctx >>= ensure "unexpected request bytes" . B.null
    quiet (watchedSockets peer)
    modifyIORef' (completedCases peer) (+1)
  ensure ("peer timeout on route " ++ show index) (result == Just ())

reply :: Int -> B.ByteString -> B.ByteString -> B.ByteString
reply code body headers = "HTTP/1.1 " <> decimal code <> " Synthetic\r\nContent-Length: "
                       <> decimal (B.length body) <> "\r\n" <> headers <> "\r\n" <> body
  where decimal = B.pack . show

ordinaryCases :: Peer -> IO ()
ordinaryCases peer = do
  let rates = "x-Ratelimit-LIMIT: 7\r\nX-RateLimit-Remaining: 0\r\nX-Ratelimit-Reset: 99\r\n"
      early = "HTTP/1.1 103 Early Hints\r\nLink: </ignored>\r\nX-RateLimit-Limit: 3\r\n\r\n"
      ok = "Success 200"
      run = exercise peer
      position code body fields = run 4 "ordinary" (reply code body fields)
  forM_ (zip [0..] bodies) $ \(i,body) -> do
    run i "rates" (early <> reply 200 body rates) ok
    run i "rates" (early <> reply 429 body rates) "Failure 429 Throttled"
    run i "ordinary" (early <> reply 500 body rates) "Failure 500 ServerFailure"
  putStrLn "PASS nine routes with 103 followed by 200/429/500"
  forM_ [9..length targets - 1] $ \i -> run i "ordinary" (reply 403 "[]" "") "Failure 403 Forbidden"
  putStrLn "PASS query combinations and exact request bytes"
  run 23 "ordinary" (reply 200 ("[" <> orderBody <> "]") "") ok
  forM_ [(101,"UnexpectedStatus"),(204,"UnexpectedSuccess"),(207,"UnexpectedSuccess"),
         (400,"ClientFailure"),(401,"Authentication"),(403,"Forbidden"),(404,"NotFound"),
         (422,"ClientFailure"),(429,"Throttled"),(503,"ServerFailure"),(600,"UnexpectedStatus")] $
    \(code,category) -> position code "private-message{" "" ("Failure " ++ show code ++ " " ++ category)
  forM_ [(301,"http://127.0.0.1:8080/"),(302,"https://api.alpaca.markets/"),
         (303,"https://paper-api.alpaca.markets.invalid/"),(307,"https://127.0.0.1:8080/"),(308,"/v2/account")] $
    \(code,location) -> position code "[]" ("Location: " <> location <> "\r\nSet-Cookie: x=y\r\n")
                          ("Failure " ++ show code ++ " Redirect")
  position 200 "[]" "Set-Cookie: x=y\r\nConnection: keep-alive\r\n" ok
  position 200 "[]" "" ok
  let params = serverParams peer
      tls12 = params{TLS.serverSupported=(TLS.serverSupported params){TLS.supportedVersions=[TLS.TLS12]}}
  exercise peer{serverParams=tls12} 4 "ordinary" (reply 200 "[]" "") ok
  run 4 "badRates" (reply 200 "[]" "X-RateLimit-Limit: 7\r\nx-ratelimit-remaining: 8\r\nX-RateLimit-Reset: -1\r\n") ok
  run 4 "badRates" (reply 429 "[]" (rates <> "X-RateLimit-Remaining: 2\r\nX-RateLimit-Reset: abc\r\n")) "Failure 429 Throttled"
  forM_ ["","{","[{}]","null"] $ \body -> position 200 body "" "Failure 200 MalformedSuccess"
  putStrLn "PASS status, redirects, stale connection, rates and malformed projections"

runOrdinary :: IO ()
runOrdinary = do
  binary <- getExecutablePath
  credential <- TLS.credentialLoadX509 "leaf" "leaf.key" >>= either fail pure
  let defaults = TLS.defaultParamsServer
      params = defaults{TLS.serverShared=(TLS.serverShared defaults){TLS.sharedCredentials=TLS.Credentials [credential]}}
      proxies = [(key,"http://127.0.0.1:8443") | key <- ["http_proxy","HTTP_PROXY","https_proxy","HTTPS_PROXY","all_proxy","ALL_PROXY"]]
      overrides = [("APCA_API_BASE_URL","http://127.0.0.1:8080"),("APCA_API_KEY_ID","poison-id"),
                   ("APCA_API_SECRET_KEY","poison-secret"),("SYSTEM_CERTIFICATE_PATH","unknown"),
                   ("SSL_CERT_FILE","unknown"),("SSLKEYLOGFILE","no-key-log"),("LANG","C.UTF-8")]
      child = (proc binary ["peer"]){env=Just (proxies ++ overrides),std_in=CreatePipe,std_out=CreatePipe,std_err=CreatePipe}
  withListener 443 $ \origin -> withListener 8443 $ \proxy -> withListener 8080 $ \redirect -> do
    let listeners = [origin,proxy,redirect]
    mapM_ canary listeners
    quiet listeners
    completed <- withCreateProcess child $ \stdinPipe stdoutPipe stderrPipe process -> do
      let pipe = maybe (fail "missing child pipe") pure
      input <- pipe stdinPipe
      output <- pipe stdoutPipe
      err <- pipe stderrPipe
      hSetBuffering input LineBuffering
      count <- newIORef 0
      ordinaryCases (Peer origin listeners input output count params)
      hClose input
      ended <- timeout 5000000 (waitForProcess process)
      ensure "child exit" (ended == Just ExitSuccess)
      hIsEOF output >>= ensure "unexpected child stdout"
      hIsEOF err >>= ensure "unexpected child stderr"
      readIORef count
    threadDelay 50000
    quiet listeners
    ensure "ordinary contract case count" (completed == 79)
    putStrLn ("PASS ordinary Haskell peer, " ++ show completed ++ " connections and exact requests")
