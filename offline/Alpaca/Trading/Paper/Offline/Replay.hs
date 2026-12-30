module Alpaca.Trading.Paper.Offline.Replay
  ( a, b, u, t0, t1, t2, t3, authOK, ack, authIn, listenIn
  , OrderBody(..), orderBody, trade, execution, http, result, baseline, finalA, finalB
  , Expected(..), Action(..), Turn(..), runScript, runScriptObserved, runWithTransport, summary, finalView, View(..)
  , gapped, gappedTurns, checkGapped, report
  ) where

import Alpaca.Trading.Decimal (decimalText)
import Alpaca.Trading.Paper.Offline.Orders
import Alpaca.Trading.Paper.Offline.Driver
import Alpaca.Trading.Paper.Offline.Session
import Alpaca.Trading.Read (Presence(..), method, target)
import Alpaca.Trading.TradeUpdates
import Control.Monad (unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import System.Timeout (timeout)

a, b, u, t0, t1, t2, t3 :: Text
a = "10000000-0000-4000-8000-000000000001"
b = "10000000-0000-4000-8000-000000000002"
u = "10000000-0000-4000-8000-000000000003"
t0 = "2027-01-02T03:04:00Z"
t1 = "2027-01-02T03:04:01Z"
t2 = "2027-01-02T03:04:02Z"
t3 = "2027-01-02T03:04:03Z"

authOK, ack, authIn, listenIn :: B.ByteString
authOK = "{\"stream\":\"authorization\",\"data\":{\"action\":\"authenticate\",\"status\":\"authorized\"}}"
ack = "{\"stream\":\"listening\",\"data\":{\"streams\":[\"trade_updates\"]}}"
authIn = "{\"action\":\"auth\",\"key\":\"invented-key-canary\",\"secret\":\"invented-secret-canary\"}"
listenIn = "{\"action\":\"listen\",\"data\":{\"streams\":[\"trade_updates\"]}}"

data OrderBody = OrderBody Text Text Text B.ByteString [B.ByteString]

quoted :: Text -> B.ByteString
quoted t = "\"" <> encodeUtf8 t <> "\""

orderBody :: OrderBody -> B.ByteString
orderBody (OrderBody uid status time quantity extras) = object $
  ["\"notional\":null", "\"type\":\"limit\"", "\"time_in_force\":\"day\"",
   "\"qty\":\"0.900\""]
  ++ ["\"id\":" <> quoted uid | uid /= ""]
  ++ ["\"status\":" <> quoted status | status /= ""]
  ++ ["\"updated_at\":" <> quoted time | time /= ""]
  ++ ["\"filled_qty\":" <> quantity | not (B.null quantity)]
  ++ extras

object :: [B.ByteString] -> B.ByteString
object fields = "{" <> B.intercalate "," fields <> "}"

trade :: Text -> B.ByteString -> [B.ByteString] -> B.ByteString
trade event embedded fields = object
  ["\"stream\":\"trade_updates\"",
   "\"data\":" <> object (["\"event\":" <> quoted event, "\"order\":" <> embedded] ++ fields)]

execution :: Text -> Text -> Text -> Text -> [B.ByteString]
execution ident moment qty price =
  ["\"timestamp\":" <> quoted moment, "\"qty\":" <> quoted qty, "\"price\":" <> quoted price,
   "\"position_qty\":\"8\"", "\"provider_message\":\"invented-payload-canary\""]
  ++ ["\"execution_id\":" <> quoted ident | ident /= ""]

http :: Int -> [B.ByteString] -> B.ByteString -> B.ByteString
http code headers body = "HTTP/1.1 " <> C.pack (show code) <> " Test\r\n"
    <> B.concat [header <> "\r\n" | header <- headers]
    <> "Content-Length: " <> C.pack (show (B.length body)) <> "\r\n\r\n" <> body

result :: B.ByteString -> B.ByteString
result = http 200 ["X-RateLimit-Remaining: 8"]

baseline, finalA, finalB :: B.ByteString
baseline = "{\"notional\":null,\"type\":\"limit\",\"time_in_force\":\"day\",\"id\":\"10000000-0000-4000-8000-000000000001\",\"status\":\"new\",\"filled_qty\":\"0.00\",\"filled_avg_price\":null,\"updated_at\":\"2027-01-02T03:04:00Z\"}"
finalA = "{\"notional\":null,\"type\":\"limit\",\"time_in_force\":\"day\",\"id\":\"10000000-0000-4000-8000-000000000001\",\"status\":\"filled\",\"filled_qty\":\"0.3000\",\"filled_avg_price\":\"12.3400\",\"updated_at\":\"2027-01-02T03:04:03Z\"}"
finalB = "{\"notional\":null,\"type\":\"limit\",\"time_in_force\":\"day\",\"id\":\"10000000-0000-4000-8000-000000000002\",\"status\":\"canceled\",\"filled_qty\":\"0\",\"filled_avg_price\":null,\"updated_at\":\"2027-01-02T03:04:02Z\"}"

data Expected = Opening Epoch Tick | Sending Epoch Tick B.ByteString
              | Pinging Epoch Int Tick | Closing Epoch
              | Reading Int Epoch Text Text Tick | Canceling Int
              | InPhase Phase | SawGap Gap
              | Observed Text Text FillKind Text Text Text | Correction
  deriving Eq

data Action = Event Input | Answer Int B.ByteString | Peer (IO Input) | AwaitWrite | WireMessage

data Turn = Turn Tick [Action] [Expected]

summary :: Command -> Expected
summary command = case command of
  Open epoch due -> Opening epoch due
  Send epoch _ due bytes -> Sending epoch due bytes
  Ping epoch token due -> Pinging epoch token due
  Close epoch -> Closing epoch
  Get job -> let r = readRequest job
             in Reading (ticket job) (readEpoch job) (method r) (target r) (readTimeout job)
  CancelRead number -> Canceling number
  Transition p -> InPhase p
  GapObserved gap -> SawGap gap
  Corrected RestCorrection -> Correction
  Executed (Observation uid ident (Signature kind moment qty price)) ->
    Observed uid ident kind (displayTime moment) (decimalText qty) (decimalText price)

-- The script is the only peer. Every outbound effect, including a GET,
-- must match an explicit expectation before the next turn can answer it.
runScript :: [Text] -> [Turn] -> IO Session
runScript = runScriptObserved (const id)

-- The observation transform is used by disposable oracle controls.
runScriptObserved :: (Tick -> [Expected] -> [Expected]) -> [Text] -> [Turn] -> IO Session
runScriptObserved = runWithTransport scriptedTransport

runWithTransport :: Transport -> (Tick -> [Expected] -> [Expected]) -> [Text] -> [Turn] -> IO Session
runWithTransport peer observe ids turns = withDriver peer $ \driver -> do
  (first, commands) <- either (fail . show) pure (begin 0 ids)
  unless (map summary commands == [InPhase Connecting, Opening 1 (seconds 5)]) $
    fail "unexpected session start"
  initialized <- executeEffects driver 0 first commands
  walk driver 0 0 initialized turns
  where
    walk :: Driver -> Int -> Tick -> Session -> [Turn] -> IO Session
    walk _ _ _ s [] = pure s
    walk driver index previous s (Turn now actions expected : remaining) = do
      let wake = [due | Just due <- [nextWake previous s, snd <$> readDeadline s]]
      unless (now >= previous && all (now <=) wake) $
        fail ("script skipped a timer in turn " ++ show index)
      setPeerClock peer now
      priority <- priorityInputs driver
      let static = priority ++ [event | Event event <- actions]
          eligibleActions = case terminalReason now static s of
            Just _ -> [Event event | Event event <- actions]
            Nothing | any disconnected static -> filter fixtureAction actions
                    | otherwise -> actions
      ready <- concat <$> traverse (pollAction driver) eligibleActions
      let deadline = [(number, ReadExpired)
                     | Just (number, due) <- [readDeadline s], now >= due]
      urgent <- priorityInputs driver
      notified <- if null deadline then pure urgent else (urgent ++) <$> peerDrain peer
      let signals = priority ++ [event | Right event <- ready] ++ notified
          replies = [reply | Left reply <- ready]
          allowed = case terminalReason now signals s of
            Just _ -> False
            Nothing -> True
      unless (null (drop 1 replies)) (fail "multiple replies for one synthetic GET")
      inputs <- if not allowed then pure signals
        else do
          before <- traverse (joinPublished driver) priority
          after <- traverse (joinPublished driver) notified
          case deadline of
            [(number, outcome)] | not (any (completion number) signals) -> do
              completed <- resolveRead driver number outcome
              pure (signals ++ completed)
            _ -> do
              ordinary <- concat <$> traverse (either (uncurry (resolveRead driver)) (pure . (: []))) ready
              pure (before ++ ordinary ++ after)
      -- Retirement may collect the write marker along with ordinary data.
      -- Join its matching worker before a reply can start the next write.
      when allowed (mapM_ (joinControlWrite driver) inputs)
      let (updated, effects) = step now inputs s
      unless (observe now (map summary effects) == expected) $
        fail ("unexpected effects in turn " ++ show index ++ " (" ++ show (phase updated)
              ++ ", GETs " ++ show (readCount updated) ++ ")")
      driven <- executeEffects driver now updated effects
      walk driver (index + 1) now driven remaining
    priorityInputs driver = do
      wire <- samplePriority (wireInbox driver)
      extra <- peerSignals peer
      pure (wire ++ extra)
    completion number (Completed other _) = number == other
    completion number (CompletedAt _ other _) = number == other
    completion _ _ = False
    disconnected (Lost _ _) = True
    disconnected _ = False
    fixtureAction (Peer _) = False
    fixtureAction AwaitWrite = False
    fixtureAction WireMessage = False
    fixtureAction _ = True
    pollAction _ (Answer number wire) = pure [Left (number, Raw wire)]
    pollAction driver (Peer callback) = do
      received <- timeout (seconds 1) callback
      traverse (fmap Right . joinPublished driver) (maybe [] (: []) received)
    pollAction driver AwaitWrite = do
      _ <- timeout (seconds 1) (awaitWrite driver)
      pure []
    pollAction driver WireMessage = pollAction driver (Peer (takeMessage (wireInbox driver)))
    pollAction _ (Event (Completed number resultValue)) = pure [Left (number, Typed resultValue)]
    pollAction _ (Event event) = pure [Right event]

data View = View Text Text (Presence Text) Text deriving Eq

finalView :: Tracked -> Maybe View
finalView tracked = do
  s <- view tracked
  let average = case snapshotAverage s of
        Missing -> Missing
        ExplicitNull -> ExplicitNull
        Present decimal -> Present (decimalText decimal)
  pure (View (snapshotStatus s) (decimalText (snapshotQuantity s)) average (displayTime (snapshotTime s)))

displayTime :: UTCTime -> Text
displayTime = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"


gapped :: Bool -> IO Session
gapped = runScript [a,b] . gappedTurns

gappedTurns :: Bool -> [Turn]
gappedTurns delivered =
  [ Turn 0 [Event (Upgraded 1)] [InPhase Authorizing, Sending 1 (seconds 5) authIn]
  , Turn 0 [Event (Received 1 authOK)] [InPhase Subscribing, Sending 1 (seconds 5) listenIn]
  , Turn 0 [Event (Received 1 partial), Event (Received 1 ack)]
      [InPhase Subscribed, get 1 1 a]
  , Turn 0 [Answer 1 (result baseline)] []
  , Turn (seconds 1) [] [get 2 1 b]
  , Turn (seconds 1) [Answer 2 (result initialB)] []
  , Turn (seconds 1) [Event (Received 1 partial)] [partialObserved]
  ]
  ++ [Turn (seconds 1) [Event (Received 1 intervening)]
       [Observed a "second-execution" FullFill t3 "0.200" "12.5100"] | delivered]
  ++
  [ Turn (seconds 2) [Event (Lost 1 TransportLost)]
      [SawGap TransportLost, Closing 1, InPhase Backoff]
  , Turn (seconds 3) [] [InPhase Connecting, Opening 2 (seconds 8)]
  , Turn (seconds 3) [Event (Upgraded 2)] [InPhase Authorizing, Sending 2 (seconds 8) authIn]
  , Turn (seconds 3) [Event (Received 2 authOK)] [InPhase Subscribing, Sending 2 (seconds 8) listenIn]
  , Turn (seconds 3) [Event (Received 2 ack), Event (Received 2 duplicate), Event (Received 2 older)]
      [InPhase Subscribed, get 3 2 a]
  , Turn (seconds 3) [Answer 3 (result finalA)] []
  , Turn (seconds 4) [] [get 4 2 b]
  , Turn (seconds 4) [Answer 4 (result finalB)] []
  , Turn (seconds 4) [] []
  ]
  where
    get number epoch uid = Reading number epoch "GET" ("/v2/orders/" <> uid) (seconds 30)
    avg value = ["\"filled_avg_price\":" <> value]
    initialB = orderBody (OrderBody b "new" t0 "\"0\"" (avg "null"))
    older = trade "new" baseline []
    payload = orderBody (OrderBody a "partially_filled" t1 "\"0.1000\"" (avg "\"12.0000\""))
    partial = trade "partial_fill" payload (execution "first-execution" t1 "0.100" "12.000")
    partialObserved = Observed a "first-execution" PartialFill t1 "0.100" "12.000"
    duplicate = trade "partial_fill" payload (execution "first-execution" t1 "0.10" "12")
    interveningOrder = orderBody (OrderBody a "filled" t3 "\"0.30\"" (avg "\"12.34\""))
    intervening = trade "fill" interveningOrder (execution "second-execution" t3 "0.200" "12.5100")

checkGapped :: Session -> Int -> IO ()
checkGapped s count = do
  let expected =
        [ Just (View "filled" "0.3000" (Present "12.3400") "2027-01-02T03:04:03Z")
        , Just (View "canceled" "0" ExplicitNull "2027-01-02T03:04:02Z") ]
  unless (recovered s && readCount s == 4 && map finalView (orders s) == expected
     && map freshness (orders s) == [RestConfirmed, RestConfirmed]
     && map (length . executions) (orders s) == [count, 0]) $
    fail "gapped replay oracle failed"

report :: IO B.ByteString
report = do
  gapped False >>= flip checkGapped 1
  gapped True >>= flip checkGapped 2
  pure $ C.unlines
    [ "Synthetic paper order-update replay"
    , "A REST confirmed: filled, 0.3000, 12.3400, 2027-01-02T03:04:03Z"
    , "B REST confirmed: canceled, 0, null, 2027-01-02T03:04:02Z"
    , "Each run dispatched four GETs. One run observed an execution the other missed."
    , "Final order views matched exactly in both runs."
    ]
