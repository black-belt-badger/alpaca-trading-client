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
      sparse = fst (B.breakSubstring ",\"replaces\":" ack) <> ",\"replaces\":null}"
      accepted = step patch (ok sparse)
      pair a b = accepted >> step (get oldId) (ok a) >> step (get newId) (ok b)
      check label condition = unless condition (fail label)
      verify label action script matches = do
        (actual,()) <- concurrently action script
        check label (matches actual)
        quiet
      require label = maybe (fail label) pure
  verify "invalid UUID" (trackPaper keys buy "invalid") (pure ()) isNothing
  verify "wrong UUID" (trackPaper keys buy oldId) (step (get oldId) (ok new)) isNothing
  (tracked,()) <- concurrently (trackPaper keys buy oldId) (step (get oldId) (ok original))
  quiet
  target <- require "target" tracked
  change <- either (fail . show) pure (prepareReplacement target "fixture-next" 1125)
  let replace = replacePaper keys change
      receipt = ReplaceAcknowledged oldId newId
      unknown (r,p) = r == receipt && isNothing p
  ((r,settled),()) <- concurrently replace (pair old new)
  quiet
  (success,prior,child) <- require "verified pair" settled
  check "confirmed" (r == receipt && success == ReplacementObserved oldId newId &&
    trackedId prior == oldId && trackedId child == newId)
  let fillFirst = B.init lost <> ",\"filled_at\":\"2026-01-02T03:04:03Z\"}"
      refusal = B.init rejected <> ",\"failed_at\":\"2026-01-02T03:04:04Z\"}"
  verify "competing fill" replace (pair fillFirst refusal) $ \out -> case out of
    (got, Just (result,first,second)) -> got == receipt && result == ReplacementRejected oldId newId &&
      cumulativeFill (trackedObservation first) == 10 && observedStatus (trackedObservation second) == Rejected
    _ -> False
  verify "fill after rejection" replace (pair (snapshot False "filled" "10" "05") rejected) $
    \out -> case out of
      (_,Just (Unresolved,first,_)) -> cumulativeFill (trackedObservation first) == 10
      _ -> False
  verify "complete ack" replace (step patch (ok ack) >> step (get oldId) (ok old) >> step (get newId) (ok new))
    $ \out -> case out of
      (got, Just (result,_,_)) -> got == receipt && result == ReplacementObserved oldId newId
      _ -> False
  forM_ [pair old sparse,pair old ack, pair lost new, pair old original, pair original new,
         accepted >> step (get oldId) (respond "404" "{}"),
         accepted >> step (get oldId) (ok old) >> step (get newId) ""] $ \script ->
    verify "unverified pair" replace script unknown
  forM_ ["",ok original,respond "307" "{}"] $ \bad ->
    verify "no usable acknowledgement" replace (step patch bad) $ \(got,p) ->
      got == OutcomeUnknown && isNothing p
  let byClient = "GET /v2/orders:by_client_order_id?client_order_id=fixture-next" <> common <> "\r\n"
      lostThenRecover = do
        (got,unverified) <- replacePaper keys change
        check "lost receipt" (got == OutcomeUnknown && isNothing unverified)
        recoverReplacementPaper keys change
      recoverScript bytes = step patch "" >> step (get oldId) (ok old) >> step byClient (ok bytes)
  verify "read-only recovery" lostThenRecover (recoverScript new) $ \out -> case out of
    Just (result,_,_) -> result == ReplacementObserved oldId newId
    _ -> False
  verify "unknown successor" lostThenRecover (recoverScript original) isNothing
  verify "partial competing fill" replace (pair (snapshot False "partially_filled" "3" "03") rejected) $
    \out -> case out of
      (_,Just (result,first,_)) -> result == ReplacementRejected oldId newId &&
        cumulativeFill (trackedObservation first) == 3 && cancelEligible first
      _ -> False
  putStrLn "PASS single PATCH, both GETs, lost race, unconfirmed pair and no replay"
  open <- require "partial" (trackOrder buy oldId (snapshot False "partially_filled" "3" "02"))
  let delete uid = route "DELETE" uid <> "\r\n"
      noContent = "HTTP/1.1 204 No Content\r\n\r\n"
      cancelOrder = cancelPaper keys open
      sent = step (delete oldId) noContent
      observed bytes = step (get oldId) (ok bytes)
      waiting = snapshot False "pending_cancel" "3" "03"
      final = snapshot False "canceled" "4" "04"
      complete = snapshot False "filled" "10" "04"
      acknowledged = CancelAcknowledged oldId
      outcome expected result qty (got,settlement,order) =
        got == expected && settlement == result && cumulativeFill (trackedObservation order) == qty
  verify "pending then canceled" cancelOrder (sent >> observed waiting >> observed final)
    (outcome acknowledged (CancelObserved 4) 4)
  verify "cancel fails, order still trading" cancelOrder
    (sent >> observed waiting >> observed (snapshot False "partially_filled" "4" "04"))
    (outcome acknowledged Unresolved 4)
  verify "fill beats cancel" cancelOrder (sent >> observed waiting >> observed complete)
    (outcome acknowledged (TargetClosed Filled 10) 10)
  verify "refused" cancelOrder (step (delete oldId) (respond "422" "{}") >> observed complete)
    (outcome (RequestRejected 422) (TargetClosed Filled 10) 10)
  verify "refused and unavailable" cancelOrder
    (step (delete oldId) (respond "422" "{}") >> step (get oldId) (respond "404" "{}"))
    (outcome (RequestRejected 422) Unresolved 3)
  let impossible = B.concatMap (\c -> if c == '9' then "1" else B.singleton c) final
  forM_ [observed impossible,observed waiting,observed (snapshot False "canceled" "2" "04"),
         observed (snapshot True "canceled" "4" "04"), step (get oldId) ""] $ \lastRead ->
    verify "unresolved cancel" cancelOrder (sent >> observed waiting >> lastRead) $ \out@(_,_,order) ->
      outcome acknowledged Unresolved 3 out && observedStatus (trackedObservation order) == PendingCancel
  verify "cancel confirmed successor" (cancelPaper keys child)
    (step (delete newId) noContent >> step (get newId) (ok (snapshot True "canceled" "2" "05")))
    (outcome (CancelAcknowledged newId) (CancelObserved 2) 2)
  verify "already replaced" (cancelPaper keys prior) (pure ()) (outcome NotDispatched Unresolved 0)
  forM_ ["",respond "204" "x",respond "429" "{}",B.init (respond "422" "{}")] $ \bad ->
    verify "no DELETE replay" cancelOrder (step (delete oldId) bad) (outcome OutcomeUnknown Unresolved 3)
  verify "stop at quota" cancelOrder (step (delete oldId) "HTTP/1.1 204 OK\r\nX-RateLimit-Remaining: 0\r\n\r\n")
    (outcome acknowledged Unresolved 3)
  let lostCancel = do
        answer <- cancelOrder
        check "interrupted cancellation" (outcome OutcomeUnknown Unresolved 3 answer)
        refreshCancellationPaper keys open
  verify "read after lost DELETE" lostCancel (step (delete oldId) "" >> observed final) $
    maybe False ((== CancelObserved 4) . cancellationResult)
  putStrLn "PASS single DELETE, 204, pending, canceled, competing fill, 422, unresolved and successor"
