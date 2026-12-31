module Changes (runChanges) where

import Alpaca.Trading.OrderLifecycle
import Alpaca.Trading.Paper (PaperCredentials)
import Alpaca.Trading.Paper.Submit
import Control.Concurrent.Async (concurrently)
import Control.Monad (unless, forM_)
import qualified Data.ByteString.Char8 as B
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
oldId, newId :: Text
oldId = "00000000-0000-4000-8000-000000000002"
newId = "00000000-0000-4000-8000-000000000003"

snapshot :: Bool -> B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
snapshot child state qty sec =
  "{\"id\":\"" <> encodeUtf8 (if child then newId else oldId) <>
  "\",\"client_order_id\":\"" <> (if child then "fixture-next" else "fixture-submit") <>
  "\",\"symbol\":\"FIXTURE-A\",\"asset_class\":\"us_equity\",\"qty\":\"10\",\"limit_price\":\"" <>
  (if child then "11.25" else "10.00") <>
  "\",\"side\":\"buy\",\"type\":\"limit\",\"time_in_force\":\"day\",\"order_class\":\"simple\"," <>
  "\"extended_hours\":false,\"notional\":null,\"status\":\"" <> state <>
  "\",\"filled_qty\":\"" <> qty <> "\",\"filled_avg_price\":" <>
  (if qty == "0" then "null" else "\"9.75\"") <>
  ",\"updated_at\":\"2026-01-02T03:04:" <> sec <> "Z\"" <>
  (if child then ",\"replaces\":\"" <> encodeUtf8 oldId <> "\"" else "") <>
  (if state == "replaced" then ",\"replaced_by\":\"" <> encodeUtf8 newId <> "\"" else "") <> "}"

type Bytes = B.ByteString

runChanges :: PaperCredentials -> DayLimitBuy -> Bytes -> (Bytes -> Bytes -> IO ())
           -> (Bytes -> Bytes -> Bytes) -> IO () -> IO ()
runChanges keys buy common step respond quiet = do
  let original = snapshot False "new" "0" "01"
      ack = snapshot True "accepted" "0" "02"
      old = snapshot False "replaced" "0" "03"
      new = snapshot True "new" "0" "04"
      lost = snapshot False "filled" "10" "03"
      rejected = snapshot True "rejected" "0" "04"
      body = "{\"limit_price\":\"11.25\",\"client_order_id\":\"fixture-next\"}"
      route verb uid = verb <> " /v2/orders/" <> encodeUtf8 uid <> common
      patch = route "PATCH" oldId <> "Content-Type: application/json\r\nContent-Length: " <>
        B.pack (show (B.length body)) <> "\r\n\r\n" <> body
      get uid = route "GET" uid <> "\r\n"
      ok = respond "200"
      accepted = step patch (ok ack)
      pair a b = accepted >> step (get oldId) (ok a) >> step (get newId) (ok b)
      check label condition = unless condition (fail label)
      verify label action script matches = do
        (actual,()) <- concurrently action script
        check label (matches actual)
        quiet
      require label = maybe (fail label) pure
  target <- require "target" (trackOrder buy oldId original)
  change <- either (fail . show) pure (prepareReplacement target "fixture-next" 1125)
  let replace = replacePaper keys change
      receipt = ReplaceAcknowledged oldId newId
      unknown (r,p) = r == receipt && isNothing p
  ((r,settled),()) <- concurrently replace (pair old new)
  quiet
  (success,prior,child) <- require "verified pair" settled
  check "confirmed" (r == receipt && success == ReplacementObserved oldId newId &&
    trackedId prior == oldId && trackedId child == newId)
  verify "competing fill" replace (pair lost rejected) $ \out -> case out of
    (got, Just (result,first,second)) -> got == receipt && result == ReplacementRejected oldId newId &&
      cumulativeFill (trackedObservation first) == 10 && observedStatus (trackedObservation second) == Rejected
    _ -> False
  forM_ [pair old ack, pair lost new, pair old original, pair original new,
         accepted >> step (get oldId) (respond "404" "{}"),
         accepted >> step (get oldId) (ok old) >> step (get newId) ""] $ \script ->
    verify "unverified pair" replace script unknown
  forM_ ["",ok original,respond "307" "{}"] $ \bad ->
    verify "no usable acknowledgement" replace (step patch bad) $ \(got,p) ->
      got == OutcomeUnknown && isNothing p
  putStrLn "PASS single PATCH, both GETs, lost race, unconfirmed pair and no replay"
