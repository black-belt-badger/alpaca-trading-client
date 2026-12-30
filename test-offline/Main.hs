module Main (main) where

import Alpaca.Trading.Paper.Offline.Driver (Transport(..), retireCompletion, mailbox, publish, samplePriority, scriptedTransport, takeMessage)
import Alpaca.Trading.Paper.Offline.PeerWire (fixtureRead)
import Alpaca.Trading.Paper.Offline.Orders
import Alpaca.Trading.Paper.Offline.Replay
import Alpaca.Trading.Paper.Offline.Session
import Alpaca.Trading.Paper.Response (PaperError(..))
import Alpaca.Trading.Read (Failure(..), Presence(..), decodeResponse)
import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Alpaca.Trading.TradeUpdates (FillKind(..))
import Control.Exception (IOException, displayException, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.Text as T
import WireTest (wireTests)

main :: IO ()
main = do
  let cases =
        [ ("handshake", handshake), ("exact-fields", exactFields)
        , ("duplicates-and-conflicts", duplicates), ("unattributed", attribution)
        , ("ordering", ordering), ("overlap", overlap), ("gapped-replay", gappedReplay)
        , ("rest-refusal", refusals), ("quota", quota), ("loss-and-bounds", lossBounds)
        , ("transport-integration", wireTests), ("assertion-perturbations", perturbations)
        ]
  check "case inventory" (map fst cases ==
    ["handshake", "exact-fields", "duplicates-and-conflicts", "unattributed",
     "ordering", "overlap", "gapped-replay", "rest-refusal", "quota", "loss-and-bounds",
     "transport-integration", "assertion-perturbations"])
  forM_ cases $ \(label, run) -> run >> putStrLn ("PASS " ++ label)
  putStrLn "PASS all 12 offline acceptance groups"

check :: String -> Bool -> IO ()
check label = flip unless (fail label)

at :: Int -> [Action] -> [Expected] -> Turn
at time = Turn (seconds time)

recv :: Epoch -> B.ByteString -> Action
recv epoch = Event . Received epoch

get :: Int -> Epoch -> T.Text -> Expected
get number epoch uid = Reading number epoch "GET" ("/v2/orders/" <> uid) (seconds 30)

handshaking :: Epoch -> Int -> [Turn]
handshaking epoch time =
  [ at time [Event (Upgraded epoch)] [InPhase Authorizing, Sending epoch due authIn]
  , at time [recv epoch authOK] [InPhase Subscribing, Sending epoch due listenIn]
  ]
  where due = seconds (time + 5)

subscribed :: [Turn]
subscribed = handshaking 1 0 ++ [at 0 [recv 1 ack] [InPhase Subscribed, get 1 1 a]]

cleanA :: [Turn]
cleanA = subscribed ++ [at 0 [Answer 1 (result baseline)] []]

cleanBoth :: [Turn]
cleanBoth = cleanA ++ [at 1 [] [get 2 1 b], at 1 [Answer 2 (result initialB)] []]

stopAt :: Int -> Stop -> [Action] -> Turn
stopAt now reason inputs = at now inputs [Closing 1, InPhase (Stopped reason)]

startLink :: [Turn]
startLink = take 1 subscribed

avg :: B.ByteString -> [B.ByteString]
avg value = ["\"filled_avg_price\":" <> value]

initialB, partialBody :: B.ByteString
initialB = orderBody (OrderBody b "new" t0 "\"0\"" (avg "null"))
partialBody = orderBody (OrderBody a "partially_filled" t1 "\"0.1000\"" (avg "\"12.0000\""))

partial :: T.Text -> B.ByteString
partial ident = trade "partial_fill" partialBody (execution ident t1 "0.100" "12.000")

partialFact :: T.Text -> Expected
partialFact ident = Observed a ident PartialFill t1 "0.100" "12.000"

restConfirmed :: Session -> [Maybe View] -> Bool
restConfirmed s expected = recovered s && map finalView (orders s) == expected
                        && all ((== RestConfirmed) . freshness) (orders s)

a0, a3, b2 :: Maybe View
a0 = Just (View "new" "0.00" ExplicitNull t0)
a3 = Just (View "filled" "0.3000" (Present "12.3400") t3)
b2 = Just (View "canceled" "0" ExplicitNull t2)

handshake :: IO ()
handshake = do
  let authReply action status = "{\"stream\":\"authorization\",\"data\":{\"action\":\""
            <> action <> "\",\"status\":\"" <> status <> "\"}}"
      reject before reason raw = do
        final <- runScript [a] (before ++ [stopAt 0 reason [recv 1 raw]])
        check "handshake stops before any GET" (phase final == Stopped reason && readCount final == 0)
  _ <- runScript [a] (startLink ++
    [at 0 [recv 1 authOK, recv 1 ack] [InPhase Subscribing, Closing 1, InPhase (Stopped ProtocolRefused)]])
  reject startLink AuthorizationRefused (authReply "authenticate" "unauthorized")
  reject (handshaking 1 0) AuthorizationRefused (authReply "listen" "unauthorized")
  reject startLink ProtocolRefused (authReply "listen" "authorized")
  reject startLink ProtocolRefused ack
  forM_ ["[]", "[\"trade_updates\",\"extra\"]", "7"] $
    reject (handshaking 1 0) SubscriptionRefused . ("{\"stream\":\"listening\",\"data\":{\"streams\":" <>) . (<> "}}")
  s <- runScript [a] (handshaking 1 0 ++
    [at 0 [recv 1 (partial "early")] [],
     at 0 [recv 1 ack] [InPhase Subscribed, get 1 1 a],
     at 0 [Answer 1 (result baseline), recv 1 ack] []])
  check "early update dropped, repeated ack harmless" (restConfirmed s [a0] && noExecutions s)
  let stalled phaseSteps = do
        stopped <- runScript [a] (phaseSteps ++
          [ at 5 [] [SawGap PhaseTimeout, Closing 1, InPhase Backoff]
          , at 6 [] [InPhase Connecting, Opening 2 (seconds 11)]
          , at 11 [] [SawGap PhaseTimeout, Closing 2, InPhase Backoff]
          , at 13 [] [InPhase Connecting, Opening 3 (seconds 18)]
          , at 18 [] [SawGap PhaseTimeout, Closing 3, InPhase Backoff]
          , at 22 [] [InPhase Connecting, Opening 4 (seconds 27)]
          , at 27 [] [SawGap PhaseTimeout, Closing 4, InPhase (Stopped ReconnectExhausted)] ])
        check "four total connection attempts" (currentEpoch stopped == 4 && readCount stopped == 0)
  mapM_ stalled [[], startLink, handshaking 1 0]
  _ <- runScript [a] [stopAt 0 UpgradeRefused [Event (ConnectRefused 1)]]
  _ <- runScript [a] [stopAt 0 QuotaStopped [Event (UpgradeThrottled 1)]]
  pure ()

noExecutions :: Session -> Bool
noExecutions = all (null . executions) . orders

exactFields :: IO ()
exactFields = do
  let fill = trade "fill" finalA (execution "second" t2 "0.200" "12.5100")
      same = trade "fill" (orderBody (OrderBody a "filled" t3 "\"0.30\"" (avg "\"12.34\"")))
             (execution "second" t2 "0.20" "12.51")
  one <- runScript [a] (cleanA ++ [at 0 [recv 1 (partial "first")] [partialFact "first"]])
  check "exact partial cumulative spelling" (map finalView (orders one) ==
    [Just (View "partially_filled" "0.1000" (Present "12.0000") t1)])
  filled <- runScript [a] (cleanA ++
    [ at 0 [recv 1 (partial "first")] [partialFact "first"]
    , at 0 [recv 1 fill] [Observed a "second" FullFill t2 "0.200" "12.5100"]
    , at 0 [recv 1 same] [] ])
  check "equivalent decimals preserve prior exact fields" $
    map finalView (orders filled) == [a3] && map freshness (orders filled) == [StreamObserved]
  forM_ [("\"1e-1\"", avg "\"12\""), ("0.1", avg "\"12\""),
         ("\"" <> C.replicate 65 '1' <> "\"", avg "\"12\""),
         ("\"-0.1\"", avg "\"12\""), ("\"0.1\"", [])] $ \(qty, extras) -> do
    s <- runScript [a] (cleanA ++
      [at 1 [recv 1 (trade "new" (orderBody (OrderBody a "new" t1 qty extras)) [])] [get 2 1 a]])
    check "invalid amount cannot replace view" $
      map finalView (orders s) == [a0] && map freshness (orders s) == [Uncertain]
  let zero extras = trade "new" (orderBody (OrderBody a "new" t1 "\"0\"" extras)) []
  forM_ [([], Missing), (avg "null", ExplicitNull)] $ \(extras, expected) -> do
    s <- runScript [a] (cleanA ++ [at 0 [recv 1 (zero extras)] []])
    check "zero average presence" (map finalView (orders s) == [Just (View "new" "0" expected t1)])

duplicates :: IO ()
duplicates = do
  let revised = orderBody (OrderBody a "partially_filled" t2 "\"0.1000\"" (avg "\"12.0000\""))
      equivalent = trade "partial_fill" revised (execution "shared" "2027-01-02T04:04:01+01:00" "0.10" "12")
      changed = trade "partial_fill" revised (execution "shared" t1 "0.11" "12")
      bBody = orderBody (OrderBody b "partially_filled" t1 "\"0.1000\"" (avg "\"12.0000\""))
      bEvent = trade "partial_fill" bBody (execution "shared" t1 "0.100" "12.000")
  s <- runScript [a,b] (cleanBoth ++
    [ at 1 [recv 1 (partial "shared"), recv 1 equivalent, recv 1 bEvent]
      [partialFact "shared", Observed b "shared" PartialFill t1 "0.100" "12.000"]
    , at 2 [recv 1 changed] [get 3 1 a] ])
  check "duplicate snapshot still advances, conflicting signature stays first, keys scoped" $
    map freshness (orders s) == [Uncertain, StreamObserved]
    && map (length . executions) (orders s) == [1,1]
    && take 1 (map finalView (orders s)) == [Just (View "partially_filled" "0.1000" (Present "12.0000") t2)]
  let ids = map (T.pack . show) [1 .. 129 :: Int]
  cached <- runScript [a] (cleanA ++
    [at 0 [recv 1 (partial ident)] [partialFact ident] | ident <- ids]
    ++ [at 0 [recv 1 (partial "1")] [partialFact "1"]])
  check "FIFO eviction does not change order totals" $
    map (length . executions) (orders cached) == [128]
    && map finalView (orders cached) == [Just (View "partially_filled" "0.1000" (Present "12.0000") t1)]

attribution :: IO ()
attribution = do
  let tracked event status = trade event (orderBody (OrderBody a status t1 "\"0\"" (avg "null"))) []
      unknownAmount = trade "new" (orderBody (OrderBody a "new" t1 "false" [])) []
      replacement = trade "replaced" (orderBody (OrderBody a "replaced" t1 "\"0\""
         (avg "null" ++ ["\"replaced_by\":\"10000000-0000-4000-8000-000000000003\""]))) []
      malformed fields = trade "new" (orderBody (OrderBody "" "new" t1 "\"0\"" fields)) []
      invalidIdFields =
        [ execution "" t1 "0.100" "12.000"
        , execution "" t1 "0.100" "12.000" ++ ["\"execution_id\":\" \\u2028\""]
        , execution "" t1 "0.100" "12.000" ++ ["\"execution_id\":\"\\u0000\""]
        , execution "" t1 "0.100" "12.000" ++ ["\"execution_id\":\"" <> C.replicate 129 'i' <> "\""]
        , execution "" t1 "0.100" "12.000" ++ ["\"event_id\":\"event-only\""]
        , execution "" t1 "0.100" "12.000" ++ ["\"legs\":[{\"execution_id\":\"leg-only\"}]"]
        , execution "invalid-timestamp" "2027-01-02T03:04:01" "0.100" "12.000"
        , execution "zero-event-quantity" t1 "0" "12.000"
        , execution "negative-event-price" t1 "0.100" "-1"
        ]
  forM_ [malformed [], malformed ["\"id\":null"], malformed ["\"id\":\"bad\""]] $ \event -> do
    s <- runScript [a,b] (cleanBoth ++ [at 2 [recv 1 event] [get 3 1 a]])
    check "unattributed update dirties every tracked order" (map freshness (orders s) == [Uncertain, Uncertain])
  forM_ ([unknownAmount, tracked "future_event" "new", tracked "new" "future_status"]
       ++ map (trade "partial_fill" partialBody) invalidIdFields) $ \event -> do
    s <- runScript [a,b] (cleanBoth ++ [at 2 [recv 1 event] [get 3 1 a]])
    check "attributable bad data dirties only A" (map freshness (orders s) == [Uncertain, RestConfirmed] && noExecutions s)
  s <- runScript [a,b] (cleanBoth ++
    [at 2 [recv 1 (trade "future" (orderBody (OrderBody u "new" t1 "false" [])) []),
            recv 1 replacement] []])
  check "untracked order cannot affect allowlist" $
    map freshness (orders s) == [StreamObserved, RestConfirmed] && map key (orders s) == [a,b]

ordering :: IO ()
ordering = do
  let body status time quantity = orderBody (OrderBody a status time quantity (avg "\"12.0000\""))
      newer = trade "done_for_day" (body "done_for_day" t2 "\"0.20\"") []
      old = trade "partial_fill" partialBody (execution "late" t3 "0.100" "12.000")
      next = trade "new" (body "new" t3 "\"0.2000\"") []
      conflicts = [body "canceled" t2 "\"0.20\"", body "done_for_day" t2 "\"0.21\"",
                   body "new" t3 "\"0.10\""]
      correction = body "new" t2 "\"0.10\""
  ordered <- runScript [a] (cleanA ++ [at 0 [recv 1 newer, recv 1 old, recv 1 next]
    [Observed a "late" PartialFill t3 "0.100" "12.000"]])
  check "event time does not rank snapshots and done-for-day does not freeze" $
    map finalView (orders ordered) == [Just (View "new" "0.2000" (Present "12.0000") t3)]
  forM_ conflicts $ \bodyConflict -> do
    s <- runScript [a] (cleanA ++
      [at 0 [recv 1 newer, recv 1 old] [Observed a "late" PartialFill t3 "0.100" "12.000"],
       at 1 [recv 1 (trade "new" bodyConflict [])] [get 2 1 a],
       at 1 [Answer 2 (result correction)] [Correction]])
    check "equal-time REST can correct even downward" $
      restConfirmed s [Just (View "new" "0.10" (Present "12.0000") t2)]

overlap :: IO ()
overlap = do
  let conflict = trade "canceled" (orderBody (OrderBody a "canceled" t0 "\"0\"" (avg "null"))) []
      newer = trade "new" (orderBody (OrderBody a "new" t1 "\"0\"" (avg "null"))) []
      older = trade "new" baseline []
      retry = [at 1 [] [get 2 1 a], at 1 [Answer 2 (result finalA)] []]
      reconnect =
        [ at 0 [recv 1 (partial "old-queued"), Event (Lost 1 TransportLost)]
               [SawGap TransportLost, Closing 1, InPhase Backoff]
        , at 1 [] [InPhase Connecting, Opening 2 (seconds 6)] ]
        ++ handshaking 2 1
        ++ [at 1 [recv 2 ack, recv 1 (partial "late-epoch")] [InPhase Subscribed]]
  forM_ [[recv 1 newer], [recv 1 older, recv 1 conflict]] $ \incoming -> do
    s <- runScript [a] (subscribed ++
      [at 0 (incoming ++ [Answer 1 (result finalA)]) []] ++ retry)
    check "same-epoch superseded result requires stable follow-up" (restConfirmed s [a3] && readCount s == 2)
  s <- runScript [a] (subscribed ++
    [at 0 [recv 1 newer] [], at 0 [Answer 1 (result finalA)] [],
     at 1 [] [get 2 1 a], at 1 [recv 1 older, Answer 2 (result finalA)] []])
  check "older harmless frame preserves current generation" (restConfirmed s [a3])
  quotaBeforeRetry <- runScript [a] (subscribed ++ take 1 reconnect ++
    [at 1 [Answer 1 (http 429 [] "")] [InPhase (Stopped QuotaStopped)]])
  check "old quota beats the due retry" (currentEpoch quotaBeforeRetry == 1)
  let openAgain epoch time =
        [at time [] [InPhase Connecting, Opening epoch (seconds (time + 5))]]
        ++ handshaking epoch time ++ [at time [recv epoch ack] [InPhase Subscribed]]
      lastAttempt = subscribed ++ take 1 reconnect ++ openAgain 2 1
        ++ [at 1 [Event (Lost 2 TransportLost)] [SawGap TransportLost, Closing 2, InPhase Backoff]]
        ++ openAgain 3 3
        ++ [at 3 [Event (Lost 3 TransportLost)] [SawGap TransportLost, Closing 3, InPhase Backoff]]
        ++ openAgain 4 7
  forM_ [(http 429 [] "", QuotaStopped), (result baseline, ReconnectExhausted)] $
    \(wire, reason) -> do
      final <- runScript [a] (lastAttempt ++
        [at 7 [Event (Lost 4 TransportLost), Answer 1 wire]
           [SawGap TransportLost, Closing 4, InPhase (Stopped reason)]])
      check "matching completion survives final disconnect classification" (phase final == Stopped reason)

  pending <- mailbox
  go <- newEmptyMVar
  sent <- newEmptyMVar
  let publishedThrottle = scriptedTransport
        { readPeer = Just (\job _ -> takeMVar go >> pure (Right (decodeResponse (readRequest job) 429 [] "")))
        , publishRead = Just (\input -> publish pending 1 input >>= check "quota published" >> putMVar sent ())
        , peerSignals = samplePriority pending
        , retireRead = retireCompletion pending
        }
      failSocket = do
        putMVar go ()
        takeMVar sent
        _ <- publish pending 4 (Lost 4 TransportLost)
        takeMessage pending
  queuedQuota <- runWithTransport publishedThrottle (const id) [a] (lastAttempt ++
    [at 7 [Peer failSocket] [SawGap TransportLost, Closing 4, InPhase (Stopped QuotaStopped)]])
  check "mailbox preserves published quota at reconnect exhaustion" (phase queuedQuota == Stopped QuotaStopped)
  s2 <- runScript [a] (subscribed ++ reconnect ++
    [at 2 [Answer 1 (result finalA)] [get 2 2 a], at 2 [Answer 2 (result baseline)] []])
  check "old result cannot establish a watermark, and old data ignored" (restConfirmed s2 [a0] && noExecutions s2)
  forM_ [http 429 [] "", http 200 ["X-RateLimit-Remaining: 0"] finalA] $ \limited -> do
    s3 <- runScript [a] (subscribed ++ reconnect ++
      [at 2 [Answer 1 limited] [Closing 2, InPhase (Stopped QuotaStopped)]])
    check "obsolete epoch quota latches without confirming" (map finalView (orders s3) == [Nothing] && readCount s3 == 1)
    s4 <- runScript [a] (subscribed ++
      [at 0 [recv 1 newer, Answer 1 limited] [Closing 1, InPhase (Stopped QuotaStopped)]])
    check "obsolete generation still latches quota" (map freshness (orders s4) == [Uncertain] && readCount s4 == 1)

gappedReplay :: IO ()
gappedReplay = do
  text <- report
  check "redacted transcript" $ all (not . (`B.isInfixOf` text))
    ["invented-key-canary", "invented-secret-canary", "invented-payload-canary", "/v2/orders"]
  forM_ [(False, 1), (True, 2)] $ \(present, count) -> do
    s <- gapped present
    check "independent exact final REST tuple and observed count" $
      restConfirmed s [a3,b2] && readCount s == 4 && map attempts (orders s) == [2,2]
      && map (length . executions) (orders s) == [count,0]

refusals :: IO ()
refusals = do
  let terminal action reason = do
        s <- runScript [a] (subscribed ++ [stopAt 0 reason [action]])
        check "fatal result stops with dirty state" (phase s == Stopped reason && readCount s == 1
                                                 && map freshness (orders s) == [Uncertain])
      wire responseCode category = terminal (Answer 1 (http responseCode [] "canary")) (RestRejected category)
      local err = terminal (Event (Completed 1 (Left err))) (LocalReadFailed err)
      current404 = http 404 [] "invented-payload-canary"
      serverError = http 503 [] "invented-payload-canary"
      incomplete status time qty = orderBody (OrderBody a status time qty (avg "null"))
      followup action = do
        s <- runScript [a] (subscribed ++
          [at 0 [action] [], at 1 [] [get 2 1 a], at 1 [Answer 2 (result finalA)] []])
        check "recoverable failure consumes one attempt" (restConfirmed s [a3] && readCount s == 2)
  mapM_ (uncurry wire)
    [(401, Authentication), (403, Forbidden), (302, Redirect), (201, UnexpectedSuccess),
     (418, ClientFailure), (600, UnexpectedStatus), (200, MalformedSuccess)]
  mapM_ local [RejectedRequest, SetupFailed, TransportFailed Nothing, TransportFailed (Just 503),
               InvalidResponse (Just 401), UnsupportedEncoding 200, BodyTooLarge 200,
               TimedOut (Just 403)]
  let rejectCertificate job status = fixtureRead job status
        (ioError (userError "synthetic certificate rejection, invented-payload-canary")) (pure False)
  trustResults <- mailbox
  certificate <- runWithTransport (scriptedTransport
    { readPeer = Just rejectCertificate
    , publishRead = Just (\input -> publish trustResults 1 input >>= check "trust result published")
    , retireRead = retireCompletion trustResults
    }) (const id) [a]
    (subscribed ++ [stopAt 0 (LocalReadFailed (TransportFailed Nothing)) [Peer (takeMessage trustResults)]])
  check "synchronous trust failure redacted and blocks further attempts" (readCount certificate == 1)
  terminal (Answer 1 (result initialB)) IdentityMismatch
  followup (Event (Completed 1 (Left (TimedOut Nothing))))
  followup (Answer 1 serverError)
  forM_ [orderBody (OrderBody "" "new" t0 "\"0\"" (avg "null")),
         incomplete "" t0 "\"0\"", incomplete "new" "" "\"0\"",
         incomplete "new" t0 ""] (followup . Answer 1 . result)
  stale <- runScript [a] (subscribed ++
    [ at 0 [recv 1 (partial "one")] [partialFact "one"]
    , at 0 [Answer 1 (result finalA)] []
    , at 1 [] [get 2 1 a], at 1 [Answer 2 (result baseline)] []
    , at 2 [] [get 3 1 a], at 2 [Answer 3 (result finalA)] [] ])
  check "read older than watermark consumes an attempt" (restConfirmed stale [a3] && readCount stale == 3)
  forM_ [(current404, False), (serverError, True)] $ \(first, retryA) -> do
    let finishB = if retryA then [] else [Closing 1, InPhase (Stopped Unresolved)]
        extra = if retryA then
          [at 2 [] [get 3 1 a], at 2 [Answer 3 serverError] [],
           at 3 [] [get 4 1 a], stopAt 3 Unresolved [Answer 4 serverError]]
          else []
    s <- runScript [a,b] (subscribed ++
      [at 0 [Answer 1 first] [], at 1 [] [get 2 1 b], at 1 [Answer 2 (result finalB)] finishB]
      ++ extra)
    check "round robin preserves confirmation of unaffected orders" $
      phase s == Stopped Unresolved && map freshness (orders s) == [Uncertain, RestConfirmed]
      && map finalView (orders s) == [Nothing,b2]

quota :: IO ()
quota = do
  forM_ [[], ["X-RateLimit-Remaining: 1"], ["X-RateLimit-Remaining: 0", "X-RateLimit-Remaining: 8"]] $ \headers -> do
    s <- runScript [a,b] (subscribed ++ [stopAt 0 QuotaStopped [Answer 1 (http 429 headers "")]])
    check "throttle always latches" (readCount s == 1 && map freshness (orders s) == [Uncertain,Uncertain])
  let malformed = "HTTP/1.1 429 Rate limit\r\nmalformed\r\n\r\n"
      zero = ["X-RateLimit-Remaining: 0"]
  _ <- runScript [a,b] (subscribed ++ [stopAt 0 QuotaStopped [Answer 1 malformed]])
  _ <- runScript [a,b] (subscribed ++ [stopAt 0 (RestRejected MalformedSuccess) [Answer 1 (http 200 zero "bad")]])
  s <- runScript [a,b] (subscribed ++ [stopAt 0 QuotaStopped [Answer 1 (http 200 zero baseline)]])
  check "usable zero confirms current ID before stop" (map freshness (orders s) == [RestConfirmed,Uncertain])
  forM_ [[], ["X-RateLimit-Limit: 1", "X-RateLimit-Remaining: 10"],
              ["X-RateLimit-Remaining: 1", "X-RateLimit-Remaining: 0"]] $ \hints -> do
    s2 <- runScript [a,b] (subscribed ++
      [at 0 [Answer 1 (http 200 hints baseline)] [], at 1 [] [get 2 1 b],
       at 1 [Answer 2 (result finalB)] []])
    check "only independently paced work with inconsistent hints" (restConfirmed s2 [a0,b2])

lossBounds :: IO ()
lossBounds = do
  let idle = "{\"stream\":\"irrelevant\",\"data\":{}}"
      queue = replicate 64 (recv 1 idle)
      burst = replicate 65 (recv 1 idle)
      loss gap = [SawGap gap, Closing 1, InPhase Backoff]
      cancel reason = [Closing 1, Canceling 1, InPhase (Stopped reason)]
      badJson = ["\255", "{\"stream\":\"x\",\"data\":{\"x\":0,\"x\":1}}", "{\"canary\":"]
      tooDeep = "{\"stream\":\"x\",\"data\":{\"deep\":" <> B.replicate 15 91
                <> "0" <> B.replicate 15 93 <> "}}"
      fills cap = idle <> B.replicate (cap - B.length idle) 32
      common = cleanA ++ [at 20 queue [Pinging 1 1 (seconds 25)]]
      late offset = Event (Pong 1 1 (seconds 25 + offset))
  forM_
    [([Event (Lost 1 TransportLost), recv 1 (partial "late")], TransportLost)
    ,([recv 1 "{\"stream\":\"listening\",\"data\":{\"streams\":[]}}"], SubscriptionLost)
    ,([recv 1 "{\"action\":\"error\",\"data\":{\"error_message\":\"invented-payload-canary\"}}"], PeerError)
    ,(burst, QueueFull), ([recv 1 (fills 65537)], ResourceBreach), ([recv 1 tooDeep], ResourceBreach)]
    $ \(events, gap) -> do
      s <- runScript [a] (cleanA ++ [at 1 events (loss gap)])
      check "loss makes old view uncertain" (map freshness (orders s) == [Uncertain] && noExecutions s)
  forM_ badJson $ \raw -> do
    _ <- runScript [a] (cleanA ++ [at 1 [recv 1 raw] (loss ProtocolGap)])
    pure ()
  s <- runScript [a] (cleanA ++ [at 1 (recv 1 (fills 65536) : drop 1 queue) []])
  check "exact queue and message limits" (restConfirmed s [a0])
  _ <- runScript [a] (common ++ [at 25 (late (-1) : queue) [], at 40 [] [Pinging 1 2 (seconds 45)]])
  forM_ [[], [Event (Pong 1 2 (seconds 24))], [late 0], [late 1]] $ \signals -> do
    _ <- runScript [a] (common ++ [at 25 (signals ++ queue) (loss HeartbeatLost)])
    pure ()
  _ <- runScript [a] (common ++ [at 25 (Event StopCaller : queue) [Closing 1, InPhase (Stopped Cancelled)]])
  _ <- runScript [a] (subscribed ++ [at 0 [Event StopCaller, recv 1 (partial "late"),
                                Answer 1 (result finalA)] (cancel Cancelled)])
  _ <- runScript [a] (startLink ++ [stopAt 0 Cancelled [Event StopCaller]])
  _ <- runScript [a] (cleanA ++ [at 1 [Event (Lost 1 TransportLost)] (loss TransportLost),
                                at 1 [Event StopCaller] [InPhase (Stopped Cancelled)]])
  let uuid n = "10000000-0000-4000-800a-" <> T.justifyRight 12 '0' (T.pack (show n))
      ids = a : b : map uuid [3 .. 16 :: Int]
      rejects values = case begin 0 values of Left InvalidAllowlist -> True; _ -> False
  check "allowlist limits" $ all rejects [[], ids ++ [uuid (17 :: Int)], [uuid (3 :: Int), T.toUpper (uuid (3 :: Int))],
                                           [a,"invalid"], ["１００00000-0000-4000-8000-000000000001"]]
  let roundRobin = take 48 (cycle ids)
      failedResponse = http 503 [] "invented-payload-canary"
      dispatchCase (n, uid) =
        let time = n - 1
            ping = if time == 20 then [Pinging 1 1 (seconds 25)] else
                   [Pinging 1 2 (seconds 45) | time == 40]
            pongs = if time == 21 then [Event (Pong 1 1 (seconds 21))] else
                    [Event (Pong 1 2 (seconds 41)) | time == 41]
            expected = Reading n 1 "GET" ("/v2/orders/" <> uid) (seconds (min 30 (60 - time)))
        in [at time pongs (ping ++ [expected]), at time [Answer n failedResponse]
              [effect | n == 48, effect <- [Closing 1, InPhase (Stopped Unresolved)]]]
  limit <- runScript ids (subscribed ++ [at 0 [Answer 1 failedResponse] []]
    ++ concatMap dispatchCase (drop 1 (zip [1..] roundRobin)))
  check "16 IDs, 48 reads, three per order" (readCount limit == 48 && all ((== 3) . attempts) (orders limit))
  let uncertain = trade "future" baseline []
      delayed = subscribed ++
        [ at 20 queue [Pinging 1 1 (seconds 25)], at 21 [Event (Pong 1 1 (seconds 21))] []
        , at 30 [Event (Completed 1 (Left (TimedOut Nothing)))] [get 2 1 a]
        , at 40 [recv 1 uncertain] [Pinging 1 2 (seconds 45)]
        , at 41 [Event (Pong 1 2 (seconds 41))] []
        ]
  _ <- runScript [a] (delayed ++ [at 59 [recv 1 uncertain] [],
    at 60 [Answer 2 (result finalA)] [Closing 1, Canceling 2, InPhase (Stopped RecoveryDeadline)]])
  _ <- runScript [a] (delayed ++ [at 59 [recv 1 uncertain, Event (Lost 1 TransportLost)] (loss TransportLost),
                                at 60 [] [Canceling 2, InPhase (Stopped RecoveryDeadline)]])
  _ <- runScript [a] (common ++
    [at 25 (Event StopCaller : Event (Lost 1 TransportLost) : queue)
       [SawGap TransportLost, Closing 1, InPhase (Stopped Cancelled)]]) >>= \lost ->
      check "same-turn loss invalidates on cancellation" (map freshness (orders lost) == [Uncertain])
  let startActive = subscribed ++
        [at 20 queue [Pinging 1 1 (seconds 25)], at 21 [Event (Pong 1 1 (seconds 21))] []]
  timed <- runScript [a] (startActive ++
    [at 30 [Answer 1 (result finalA)] [get 2 1 a], at 30 [Answer 2 (result baseline)] []])
  check "30-second worker deadline discards a late successful answer" (restConfirmed timed [a0])
  newEpisode <- runScript [a] (startActive ++
    [ at 29 [Answer 1 (result baseline), recv 1 uncertain] [get 2 1 a]
    , at 40 [] [Pinging 1 2 (seconds 45)]
    , at 41 [Event (Pong 1 2 (seconds 41))] []
    , at 59 [] [get 3 1 a]
    , at 59 [Answer 3 (result finalA)] []
    ])
  check "completion then uncertainty starts a fresh recovery episode" (restConfirmed newEpisode [a3])
  pendingLoss <- mailbox
  canceled <- runWithTransport (scriptedTransport
    { setPeerClock = \tick -> if tick == seconds 1
        then publish pendingLoss 1 (Lost 1 TransportLost) >> pure ()
        else pure ()
    , peerSignals = samplePriority pendingLoss
    }) (const id) [a] (cleanA ++
      [at 1 [Event StopCaller] [SawGap TransportLost, Closing 1, InPhase (Stopped Cancelled)]])
  check "live mailbox loss invalidates on the same turn as stop" (map freshness (orders canceled) == [Uncertain])
  let beats time =
        let serial = time `div` 20
        in [at time queue [Pinging 1 serial (seconds (time + 5))],
            at (time + 1) [Event (Pong 1 serial (seconds (time + 1)))] []]
  terminal <- runScript [a] (cleanA ++ concatMap beats [20,40..880] ++
    [at 900 [recv 1 (partial "late")] [Closing 1, InPhase (Stopped SessionDeadline)]])
  check "session deadline outranks queued data and preserves clean view" $
    map freshness (orders terminal) == [RestConfirmed] && noExecutions terminal
  withLoss <- runScript [a] (cleanA ++ concatMap beats [20,40..880] ++
    [at 900 [recv 1 (partial "late"), Event (Lost 1 TransportLost)]
      [SawGap TransportLost, Closing 1, InPhase (Stopped SessionDeadline)]])
  check "loss at session deadline invalidates every ID" $
    map freshness (orders withLoss) == [Uncertain] && noExecutions withLoss

perturbations :: IO ()
perturbations = do
  let rejected label message action = do
        outcome <- try action :: IO (Either IOException ())
        check label (either (isInfixOf message . displayException) (const False) outcome)
        case outcome of
          Left failure -> check "diagnostic canaries absent" $ all
            (not . (`isInfixOf` displayException failure))
            ["invented-key-canary", "invented-secret-canary", "invented-payload-canary", "/v2/orders"]
          Right _ -> pure ()
      omitFinalGet = filter (\effect -> case effect of Reading 4 _ _ _ _ -> False; _ -> True)
      duplicateObservation effects = effects ++ [observed | observed@Observed{} <- effects]
      prematureRead time effects =
        if time == seconds 0 && null effects then [get 2 1 b] else effects
  rejected "wrong final tuple fails independent oracle" "gapped replay oracle failed" $ do
    mutated <- runScriptObserved (const id) [a,b] (map changeFinal (gappedTurns False))
    checkGapped mutated 1
  rejected "omitted final GET fails effects oracle" "unexpected effects in turn" $ do
    _ <- runScriptObserved (const omitFinalGet) [a,b] (gappedTurns False)
    pure ()
  rejected "duplicate advisory row fails effects oracle" "unexpected effects in turn" $ do
    _ <- runScriptObserved (const duplicateObservation) [a,b] (gappedTurns False)
    pure ()
  rejected "pacing bypass fails effects oracle" "unexpected effects in turn" $ do
    _ <- runScriptObserved prematureRead [a,b] cleanA
    pure ()
  where
    changeFinal (Turn now actions expected) = Turn now (map changed actions) expected
    changed (Answer 3 _) =
      Answer 3 (result (orderBody (OrderBody a "filled" t3 "\"0.3001\"" (avg "\"12.3400\""))))
    changed normal = normal
