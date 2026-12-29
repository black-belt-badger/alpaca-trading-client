{-# LANGUAGE OverloadedStrings #-}
module Main where

import Alpaca.Trading.Account
import Alpaca.Trading.Assets
import Alpaca.Trading.Clock
import Alpaca.Trading.Decimal
import Alpaca.Trading.Orders
import Alpaca.Trading.Paper
import Alpaca.Trading.Positions
import Alpaca.Trading.Read
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.Text (Text)

-- Typecheck the real operation. Main never executes this action.
snapshot :: PaperCredentials -> IO (Either PaperError (Outcome Account))
snapshot credentials = readPaper credentials account

replay :: Text -> TradingRead a -> ByteString -> (a -> Bool) -> IO ()
replay uri r bytes accept = do
  unless (method r == "GET" && target r == uri) (fail "request")
  case decodeResponse r 200 [("X-RateLimit-Remaining","4")] bytes of
    Success hints value | remaining hints == Just 4 && accept value -> pure ()
    _ -> fail "projection"
  case decodeResponse r 401 [] bytes of
    Failure 401 Authentication _ -> pure ()
    _ -> fail "classification"

build :: Either Validation a -> IO a
build = either (fail . show) pure

main :: IO ()
main = do
  case paperCredentials "" "unused" of
    Left InvalidCredentials -> pure ()
    Right _ -> fail "missing key"
  let uid = "98765432-abcd-efab-5544-112233445566"
      instrument = "{\"id\":\"98765432-abcd-efab-5544-112233445566\",\"class\":\"us_equity\",\
        \\"exchange\":\"NYSE\",\"name\":\"Fabricated\",\"symbol\":\"XY.A\",\"status\":\"active\",\
        \\"tradable\":true,\"marginable\":false,\"shortable\":false,\"fractionable\":false}"
      holding = "{\"asset_id\":\"98765432-abcd-efab-5544-112233445566\",\"symbol\":\"XY.A\",\
        \\"asset_class\":\"us_equity\",\"exchange\":\"NYSE\",\"asset_marginable\":false,\
        \\"qty\":\"4.010\",\"side\":\"long\",\"cost_basis\":\"8.02\",\"market_value\":\"8.02\",\
        \\"avg_entry_price\":\"2\",\"current_price\":\"2\",\"lastday_price\":\"2\",\
        \\"unrealized_pl\":\"0\",\"unrealized_plpc\":\"0\",\"change_today\":\"0\",\
        \\"unrealized_intraday_pl\":\"0\",\"unrealized_intraday_plpc\":\"0\"}"
      ticket = "{\"type\":\"limit\",\"time_in_force\":\"gtc\",\"notional\":null,\"status\":\"newer\"}"
  directory <- build (assets noAssetFilters{filterStatus=Just "active"})
  detail <- build (asset "XY.A")
  owned <- build (position uid)
  page <- build (orders noOrderFilters{limit=Just 3})
  numbered <- build (order uid Nothing)
  tagged <- build (orderByClientId "local test")
  replay "/v2/account" account
    "{\"id\":\"98765432-abcd-efab-5544-112233445567\",\"status\":\"ACTIVE\",\"account_number\":null}"
    ((== ExplicitNull) . accountNumber)
  replay "/v2/clock" clock
    "{\"timestamp\":\"2030-10-10T12:00:00Z\",\"is_open\":true,\"next_open\":\"2030-10-11T12:00:00Z\",\"next_close\":\"2030-10-10T20:00:00Z\"}" isOpen
  replay "/v2/assets?status=active" directory ("[" <> instrument <> "]") ((== ["XY.A"]) . map assetSymbol)
  replay "/v2/assets/XY.A" detail instrument tradable
  replay "/v2/positions" positions "[]" null
  replay ("/v2/positions/" <> uid) owned holding ((== "4.010") . decimalText . positionQty)
  replay "/v2/orders?limit=3" page ("[" <> ticket <> "]") ((== [Nothing]) . map notional)
  replay ("/v2/orders/" <> uid) numbered ticket ((== Just (Unknown "newer")) . orderStatus)
  replay "/v2/orders:by_client_order_id?client_order_id=local%20test" tagged ticket
    ((== Known "gtc") . timeInForce)
  putStrLn "PASS installed API and Client, nine offline projections"
