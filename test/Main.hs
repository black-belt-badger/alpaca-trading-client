{-# LANGUAGE GADTs #-}
module Main where

import qualified OrdinaryPeer
import Alpaca.Trading.Account (account)
import Alpaca.Trading.Assets
import Alpaca.Trading.Clock (clock)
import qualified Alpaca.Trading.Orders as O
import Alpaca.Trading.Paper
import Alpaca.Trading.Paper.Dispatch
import Alpaca.Trading.Paper.Engine (deadline, execute)
import Alpaca.Trading.Paper.Response (Limits(..), production, response)
import Alpaca.Trading.Positions
import Alpaca.Trading.Read
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Exception (fromException)
import Control.Monad (forM_, unless)
import qualified Data.ByteString.Char8 as B
import Data.Either (isLeft)
import Data.IORef
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import System.Environment (getArgs, getExecutablePath)
import System.IO (BufferMode(..), hSetBuffering, isEOF, stdout)
import System.Process (callProcess)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

data Case where
  Case :: TradingRead a -> Case

routes :: Either Validation [Case]
routes = do
  let af = noAssetFilters
      ofil = O.noOrderFilters
      uid = "21212121-3456-789a-bcde-ffabccddeeff"
      start = "2032-03-04T01:02:03Z"
      end = "2032-03-04T02:03:04Z"
  sequence $
    [ pure (Case account), pure (Case clock), Case <$> assets af
    , Case <$> asset "AB/CD", pure (Case positions), Case <$> position "Q.X"
    , Case <$> O.orders ofil, Case <$> O.order uid (Just False)
    , Case <$> O.orderByClientId "mark+ %=λ&"
    , Case <$> O.orderByClientId "test%2Fcase", Case <$> O.orderByClientId "x"
    , Case <$> O.orderByClientId (T.replicate 128 "x")
    , Case <$> O.order uid Nothing, Case <$> O.order uid (Just True)
    , Case <$> asset uid, Case <$> position "CD/EF"
    ] ++ map (fmap Case . assets)
    [ af{filterStatus=Just "active"}, af{filterClass=Just "crypto"}
    , af{filterExchanges=["ARCA","NYSE"]}, af{filterAttributes=["ipo","has_options"]}
    , AssetFilters (Just "inactive") (Just "us_index") ["INDEX"] ["ipo"]
    ] ++ map (fmap Case . O.orders)
    [ ofil{O.status=Just "open"}, ofil{O.status=Just "closed"}
    , ofil{O.limit=Just 1}, ofil{O.limit=Just 500}
    , ofil{O.after=Just start}, ofil{O.until=Just end}, ofil{O.direction=Just "asc"}
    , ofil{O.nested=Just False}, ofil{O.symbols=["AA","A+B &λ"]}
    , ofil{O.side=Just "buy"}, ofil{O.classes=["us_equity","crypto"]}
    , ofil{O.beforeOrderId=Just "A&="}, ofil{O.afterOrderId=Just "B%" }
    , O.OrderFilters (Just "all") (Just 1) (Just start) (Just end) (Just "desc")
        (Just True) ["AB","CD"] (Just "sell") ["all"] Nothing Nothing
    ]

-- All other ledger method/path pairs, with concrete synthetic segments.
excluded :: [(B.ByteString,B.ByteString)]
excluded = [(m,p) | (p,ms) <- rows, m <- B.words ms]
  where
    rows =
      [ ("/v1/locates","GET POST"), ("/v1/locates/a","GET"), ("/v1/locates/quotes","GET")
      , ("/v2beta1/events/activities","GET"), ("/v2/account/activities","GET")
      , ("/v2/account/activities/a","GET"), ("/v2/account/configurations","GET PATCH")
      , ("/v2/account/portfolio/history","GET"), ("/v2/calendar","GET")
      , ("/v2/corporate_actions/announcements","GET"), ("/v2/corporate_actions/announcements/a","GET")
      , ("/v2/options/contracts","GET"), ("/v2/options/contracts/a","GET")
      , ("/v2/orders","DELETE POST"), ("/v2/orders/a","DELETE PATCH")
      , ("/v2/positions","DELETE"), ("/v2/positions/a","DELETE")
      , ("/v2/positions/a/do-not-exercise","POST"), ("/v2/positions/a/exercise","POST")
      , ("/v2/tokenization/mint","POST"), ("/v2/tokenization/requests","GET")
      , ("/v2/tokenization/requests/a","GET"), ("/v2/tokenization/requests:by_client_request_id","GET")
      , ("/v2/wallets","GET"), ("/v2/wallets/fees/estimate","GET")
      , ("/v2/wallets/transfers","GET"), ("/v2/wallets/transfers/a","GET")
      , ("/v2/wallets/travel-rule/vasps","GET"), ("/v2/wallets/whitelists","GET POST")
      , ("/v2/wallets/whitelists/a","DELETE"), ("/v2/wallets/whitelists/a/travel-rule-info","PATCH")
      , ("/v2/watchlists","GET POST"), ("/v2/watchlists/a","DELETE GET POST PUT")
      , ("/v2/watchlists/a/b","DELETE"), ("/v2/watchlists:by_name","DELETE GET POST PUT")
      , ("/v3/calendar/a","GET"), ("/v3/clock","GET")
      ]

local :: IO ()
local = do
  forM_ [""," ","\t","x y","\r\nX: y","\NUL","\DEL","\128","x\255"] $ \bad ->
    check "credentials" (isLeft (paperCredentials bad "ok") && isLeft (paperCredentials "ok" bad))
  check "constants" (micros production == 30000000 && maxBody production == 33554432
                     && maxLine production == 8192 && maxFields production == 100
                     && maxHeaders production == 65536)
  check "paper authority" (host == "paper-api.alpaca.markets")
  let prefix verb uri authority = verb <> " " <> uri <> " HTTP/1.1\r\nHost: " <> authority
                                <> "\r\nConnection: close\r\nAccept-Encoding: identity\r\n"
      standard = prefix "GET" "/v2/account" host
      refused = check "dispatch" . not . approved account
  check "ledger" (length excluded == 49 && approved account standard)
  forM_ excluded $ \(verb,uri) -> do
    refused (prefix verb uri host)
    check "excluded GET" (verb /= "GET" || not (canonical (T.pack (B.unpack uri)) []))
  forM_ ["POST","PUT","DELETE","PATCH"] $ \verb -> refused (prefix verb "/v2/account" host)
  forM_ ["api.alpaca.markets",host <> ".invalid",host <> ":8443"] $ \h ->
    refused (prefix "GET" "/v2/account" h)
  forM_ ["\r\nbody","X-HTTP-Method-Override: POST\r\n","Host: override\r\n","Cookie: a=b\r\n"] $
    refused . (standard <>)
  forM_ ["/unknown","http://paper-api.alpaca.markets/v2/account","//other/v2/account",
         "https://paper-api.alpaca.markets/v2/account","/v2/wallets?asset=QQ"] $ \uri ->
    refused (prefix "GET" uri host)
  forM_ ["/v2/assets/","/v2/positions/"] $ \base ->
    forM_ ["a%2fb","test%2Fcase%2Fc","a%252Fb","a/b","a%2F..",".","..","a\\b","a?c","%2Fx","x%2F"] $ \s ->
      check "path" (not (canonical (base <> s) []))
  check "pre-escaped path" (isLeft (asset "test%2Fcase") && isLeft (position "test%2Fcase"))
  forM_ ["","%20","%00",T.replicate 129 "x","x+y","x%2f","x&limit=1","%","%FF"] $ \v ->
    check "client id" (not (canonical "/v2/orders:by_client_order_id" [("client_order_id",v)]))
  forM_ [[("exchange","INDEX")],[("asset_class","crypto"),("exchange","NYSE")],
         [("attributes","ipo,")],[("status","active"),("status","active")]] $
    check "asset filters" . not . canonical "/v2/assets"
  forM_ [[("limit","0")],[("limit","1"),("limit","2")],[("other","1")],[("symbols","a&side=buy")],
         [("limit","501")],[("limit","-1")],[("limit","01")],[("limit","1"),("status","open")],
         [("before_order_id","a"),("after_order_id","b")],[("asset_class","all,crypto")],
         [("symbols","a%2Cb")],[("side","unknown")],
         [("symbols","%41")],[("symbols","%FF")],[("symbols","%2F")],[("nested","False")]] $
    check "query" . not . canonical "/v2/orders"
  rs <- either (fail . show) pure routes
  forM_ rs $ \(Case r) -> do
    let uri = encodeUtf8 (target r)
        original = prefix "GET" uri host
    check "approved" (approved r original)
    check "unexpected key" (not (canonical (path r) (query r ++ [("unknown","1")])))
    forM_ [prefix "POST" uri host, prefix "GET" uri (host <> ":444"),
           original <> "X-HTTP-Method-Override: DELETE\r\n", original <> "\r\nbody"] $
      check "altered dispatch" . not . approved r
  let small = production{micros=30000}
  stalled <- deadline small (\_ -> threadDelay 500000)
  check "setup deadline" (stalled == Left (TimedOut Nothing))
  failed <- deadline production (\_ -> fail "private-marker" :: IO ())
  check "sanitized" (show failed == "Left (TransportFailed Nothing)")
  forM_ [True,False] $ \declared -> forM_ [0,1] $ \extra -> do
    let n = 33554432 + extra
        header = "HTTP/1.1 200 OK\r\n" <> (if declared then "Content-Length: " <> B.pack (show n) <> "\r\n" else "") <> "\r\n"
        blocks = header : "[]" : B.replicate (16382+extra) ' ' : replicate 2047 (B.replicate 16384 ' ')
    input <- newIORef blocks
    let pull = atomicModifyIORef' input $ \xs -> case xs of
          [] -> ([], "")
          y:ys -> (ys,y)
        queued = not . null <$> readIORef input
    result <- deadline production (\final -> response production final positions pull queued)
    check "32 MiB boundary" (case result of
      Right (Success _ []) -> extra == 0
      Left (BodyTooLarge 200) -> extra == 1
      _ -> False)
  putStrLn "PASS dispatch, credentials, deadline, production size boundaries"

child :: IO ()
child = do
  hSetBuffering stdout LineBuffering
  devices <- readFile "/proc/net/dev"
  names <- readFile "/etc/hosts"
  check "namespace" (map (take 1 . words) (drop 2 (lines devices)) == [["lo:"]]
                     && names == "127.0.0.1 paper-api.alpaca.markets\n")
  creds <- either (fail . show) pure (paperCredentials "fixture+key" "fixture%secret")
  rs <- either (fail . show) pure routes
  let run (Case r) mode = do
        let ordinary = readPaper creds r
        if mode == "cancel" then withAsync ordinary $ \worker -> do
          getLine >>= check "cancel command" . (== "cancel")
          cancel worker
          stopped <- waitCatch worker
          check "propagation" (case stopped of
            Left e -> fromException e == Just AsyncCancelled
            _ -> False)
          putStrLn "cancelled"
        else do
          outcome <- case mode of
            "slow" -> execute production{micros=2500000} creds r
            "small" -> execute production{maxBody=8,maxLine=48,maxFields=6,maxHeaders=100} creds r
            _ -> ordinary
          let hints = case outcome of
                Right (Success h _) -> h
                Right (Failure _ _ h) -> h
                Left _ -> Rates Nothing Nothing Nothing
              expected = case mode of
                "rates" -> Rates (Just 7) (Just 0) (Just 99)
                "badRates" -> Rates (Just 7) Nothing Nothing
                _ -> Rates Nothing Nothing Nothing
          check "rate metadata" (hints == expected)
          putStrLn (either show show outcome)
      loop = do
        done <- isEOF
        unless done $ do
          [index,mode] <- words <$> getLine
          run (rs !! read index) mode
          loop
  loop

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["peer"] -> child
    ["ordinary-peer"] -> OrdinaryPeer.runOrdinary
    [] -> do
      local
      binary <- getExecutablePath
      callProcess "bash" ["scripts/isolated.sh",binary]
    _ -> fail "unexpected arguments"
