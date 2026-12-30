{-# LANGUAGE BangPatterns #-}
module Alpaca.Trading.Paper.Offline.Session
  ( Session, Phase(..), Stop(..), Gap(..), Input(..), Command(..), Epoch
  , ReadJob(..), ReadResult, Tick, seconds, begin, step, nextWake, written, terminalReason
  , phase, orders, readCount, activeRead, currentEpoch, recovered
  ) where

import Alpaca.Trading.Orders (Order, order, orderId)
import Alpaca.Trading.Paper.Response (PaperError(..), micros, production)
import Alpaca.Trading.Paper.Offline.Orders
import Alpaca.Trading.Read (Outcome(..), Failure(..), Rates(..), TradingRead)
import Alpaca.Trading.TradeUpdates
import Control.Monad (guard)
import qualified Data.ByteString as B
import Data.List (findIndex, nub)
import Data.Maybe (catMaybes, isNothing, listToMaybe)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T

type Tick = Int -- monotonic microseconds relative to session start
type Epoch = Int
type ReadResult = Either PaperError (Outcome Order)

seconds :: Int -> Tick
seconds = (* 1000000)

data Stop = InvalidAllowlist | Cancelled | SessionDeadline | RecoveryDeadline
          | ReconnectExhausted | AuthorizationRefused | SubscriptionRefused
          | ProtocolRefused | UpgradeRefused | QuotaStopped | Unresolved
          | RestRejected Failure | LocalReadFailed PaperError | IdentityMismatch
  deriving (Eq, Show)

data Gap = TransportLost | ProtocolGap | SubscriptionLost | HeartbeatLost
         | PeerError | QueueFull | PhaseTimeout | ResourceBreach
  deriving (Eq, Show)

data Phase = Connecting | Authorizing | Subscribing | Subscribed | Backoff | Stopped Stop
  deriving (Eq, Show)

data Input = Upgraded Epoch | ConnectRefused Epoch | UpgradeThrottled Epoch
           | ControlWritten Epoch Phase | Lost Epoch Gap | Pong Epoch Int Tick | Received Epoch B.ByteString
           | Completed Int ReadResult | CompletedAt Tick Int ReadResult | StopCaller

data Command = Open Epoch Tick | Send Epoch Phase Tick B.ByteString
             | Ping Epoch Int Tick | Close Epoch
             | Get ReadJob | CancelRead Int
             | Transition Phase | GapObserved Gap
             | Executed Observation | Corrected Difference

data ReadJob = ReadJob
  { ticket :: !Int, readEpoch :: !Epoch, orderIndex :: !Int
  , readGeneration :: !Int, readTimeout :: !Int
  , readDue :: !Tick
  , readRequest :: TradingRead Order
  }

data Queued = DataMessage B.ByteString | WriteReady Epoch Phase | ReadReady

data Session = Session
  { phase :: !Phase
  , currentEpoch :: !Epoch
  , sessionEnd :: !Tick
  , recoveryEnd :: !(Maybe Tick)
  , phaseEnd :: !(Maybe Tick)
  , writeReady :: !Bool
  , retryCount :: !Int
  , heartbeat :: !(Maybe (Tick, Maybe (Int, Tick)))
  , pingCount :: !Int
  , orders :: ![Tracked]
  , cursor :: !Int
  , readCount :: !Int
  , allowedReadAt :: !Tick
  , activeRead :: !(Maybe ReadJob)
  , completedRead :: !(Maybe (Bool, ReadResult))
  , inbox :: !(Seq Queued)
  , dataCount :: !Int
  }

begin :: Tick -> [Text] -> Either Stop (Session, [Command])
begin now ids = do
  let indexed = map T.toLower ids
  case splitAt 16 ids of
    ([], _) -> Left InvalidAllowlist
    (_, _ : _) -> Left InvalidAllowlist
    _ | nub indexed /= indexed -> Left InvalidAllowlist
    _ -> case traverse (`order` Nothing) ids of
      Left _ -> Left InvalidAllowlist
      Right requests ->
        let limit = now + seconds 5
            session = Session Connecting 1 (now + seconds 900) (Just (now + seconds 60))
                 (Just limit) False 0 Nothing 0 (zipWith emptyOrder indexed requests) 0 0 now
                 Nothing Nothing Seq.empty 0
        in Right (session, [Transition Connecting, Open 1 limit])

recovered :: Session -> Bool
recovered s = phase s == Subscribed && isNothing (recoveryEnd s)

nextWake :: Tick -> Session -> Maybe Tick
nextWake now s = case phase s of
  Stopped _ -> Nothing
  _ -> Just $ minimum $ sessionEnd s : catMaybes
    [ recoveryEnd s, phaseEnd s, fmap heartbeatWake (heartbeat s)
    , if phase s == Subscribed && isNothing (activeRead s) && any eligible (orders s)
        then Just (max now (allowedReadAt s)) else Nothing
    ]
  where heartbeatWake (sendAt, pending) = maybe sendAt snd pending

-- One scheduler turn. Loss and deadlines take priority over ordinary
-- arrivals. Control writes and REST results have markers in arrival order.
step :: Tick -> [Input] -> Session -> (Session, [Command])
step now arrivals initial = case phase initial of
  Stopped _ -> (initial, [])
  _ | Just reason <- terminalReason now arrivals initial ->
        case loss of
          Nothing -> stop reason initial
          Just gap ->
            let (stopped, effects) = stop reason initial {orders = map dirty (orders initial)}
            in (stopped, GapObserved gap : effects)
    | otherwise ->
        let ponged = receivePong now arrivals initial
            (queued, queueGap) = foldl' enqueue (ponged, Nothing) arrivals
            (signaled, effects) =
              case loss of
                Just gap -> disconnect now gap queued
                Nothing | Just gap <- queueGap -> disconnect now gap queued
                Nothing -> applyConnect now arrivals queued
            -- A completed old read can halt a retry before it opens a
            -- new socket. Backoff only retains a REST completion marker.
            (settled, beforeRetry) =
              if phase signaled == Backoff then drain now signaled else (signaled, [])
            (timed, timerEffects) = timer now settled
            (drained, messageEffects) = drain now timed
            (ready, terminalEffects) =
              if phase drained == Backoff && isNothing (phaseEnd drained)
                then stop ReconnectExhausted drained else (drained, [])
            (final, readEffects) = dispatch now ready
        in (final, retireWrites (effects ++ beforeRetry ++ timerEffects ++ messageEffects
                                 ++ terminalEffects ++ readEffects))
  where loss = listToMaybe [gap | Lost epoch gap <- arrivals, currentSocket epoch initial]

retireWrites :: [Command] -> [Command]
retireWrites effects = filter valid effects
  where
    closed = [epoch | Close epoch <- effects]
    valid (Send epoch _ _ _) = epoch `notElem` closed
    valid (Ping epoch _ _) = epoch `notElem` closed
    valid _ = True

terminalReason :: Tick -> [Input] -> Session -> Maybe Stop
terminalReason now arrivals s
  | any isStop arrivals = Just Cancelled
  | now >= sessionEnd s = Just SessionDeadline
  | Just end <- recoveryEnd s, now >= end = Just RecoveryDeadline
  | otherwise = Nothing
  where
    isStop StopCaller = True
    isStop _ = False

-- A control acknowledgment is eligible only after its write completes.
written :: Epoch -> Phase -> Session -> Session
written epoch sentPhase s
  | currentSocket epoch s && phase s == sentPhase = s {writeReady = True}
  | otherwise = s

enqueue :: (Session, Maybe Gap) -> Input -> (Session, Maybe Gap)
enqueue (s, knownGap) arrival = case arrival of
  Received epoch raw
    | currentSocket epoch s, isNothing knownGap
    -> if B.length raw > messageBytes then (s, Just ResourceBreach)
       else if dataCount s >= 64 then (s, Just QueueFull)
       else (s {inbox = inbox s |> DataMessage raw, dataCount = dataCount s + 1}, Nothing)
  ControlWritten epoch sentPhase | currentSocket epoch s ->
    (s {inbox = inbox s |> WriteReady epoch sentPhase}, knownGap)
  Completed number result -> complete number (const True) result
  CompletedAt published number result -> complete number ((published <) . readDue) result
  _ -> (s, knownGap)
  where
    complete number timely value
      | Just job <- activeRead s, number == ticket job, isNothing (completedRead s) =
          (s {inbox = inbox s |> ReadReady, completedRead = Just (timely job, value)}, knownGap)
      | otherwise = (s, knownGap)

responseStatus :: ReadResult -> Maybe Int
responseStatus result = case result of
  Left (TimedOut code) -> code
  Left (TransportFailed code) -> code
  Left (InvalidResponse code) -> code
  Left (UnsupportedEncoding code) -> Just code
  Left (BodyTooLarge code) -> Just code
  Right (Failure code _ _) -> Just code
  Right (Success _ _) -> Just 200
  _ -> Nothing

currentSocket :: Epoch -> Session -> Bool
currentSocket epoch s = currentEpoch s == epoch
  && phase s `elem` [Connecting, Authorizing, Subscribing, Subscribed]

receivePong :: Tick -> [Input] -> Session -> Session
receivePong now inputs s
  | Just (next, Just (token, due)) <- heartbeat s
  , any (matches token due) inputs = s {heartbeat = Just (next, Nothing)}
  | otherwise = s
  where
    matches token due (Pong epoch value published) =
      currentSocket epoch s && value == token && published >= due - seconds 5 && published < due && published <= now
    matches _ _ _ = False

applyConnect :: Tick -> [Input] -> Session -> (Session, [Command])
applyConnect now inputs s
  | phase s /= Connecting = (s, [])
  | maybe False (now >=) (phaseEnd s) = (s, [])
  | currentEpoch s `elem` [epoch | UpgradeThrottled epoch <- inputs] = stop QuotaStopped s
  | currentEpoch s `elem` [epoch | ConnectRefused epoch <- inputs] = stop UpgradeRefused s
  | currentEpoch s `elem` [epoch | Upgraded epoch <- inputs] =
      phaseWrite now Authorizing authRequest s
  | otherwise = (s, [])

authRequest, listenRequest :: B.ByteString
authRequest = "{\"action\":\"auth\",\"key\":\"invented-key-canary\",\"secret\":\"invented-secret-canary\"}"
listenRequest = "{\"action\":\"listen\",\"data\":{\"streams\":[\"trade_updates\"]}}"

phaseWrite :: Tick -> Phase -> B.ByteString -> Session -> (Session, [Command])
phaseWrite now into bytes s =
  let due = min (now + seconds 5) (absoluteEnd s)
  in (s {phase = into, phaseEnd = Just due, writeReady = False}, [Transition into, Send (currentEpoch s) into due bytes])

absoluteEnd :: Session -> Tick
absoluteEnd s = maybe (sessionEnd s) (min (sessionEnd s)) (recoveryEnd s)

timer :: Tick -> Session -> (Session, [Command])
timer now s = case phase s of
  Backoff
    | Just due <- phaseEnd s, now >= due ->
        let epoch = currentEpoch s + 1
            limit = min (now + seconds 5) (absoluteEnd s)
        in (s {currentEpoch = epoch, phase = Connecting, phaseEnd = Just limit},
            [Transition Connecting, Open epoch limit])
  Subscribed
    | Just (_, Just (_, due)) <- heartbeat s, now >= due -> disconnect now HeartbeatLost s
    | Just (due, Nothing) <- heartbeat s, now >= due ->
        let token = pingCount s + 1
            pongDue = now + seconds 5
        in (s {pingCount = token, heartbeat = Just (now + seconds 20, Just (token, pongDue))},
            [Ping (currentEpoch s) token (min pongDue (absoluteEnd s))])
  p | p `elem` [Connecting, Authorizing, Subscribing]
    , Just due <- phaseEnd s, now >= due -> disconnect now PhaseTimeout s
  _ -> (s, [])

disconnect :: Tick -> Gap -> Session -> (Session, [Command])
disconnect now gap s =
  let invalidated = startRecovery now s
        {orders = map dirty (orders s), heartbeat = Nothing, inbox = Seq.filter isRead (inbox s),
         dataCount = 0, phase = Backoff, phaseEnd = Nothing}
      effects = [GapObserved gap, Close (currentEpoch s)]
      used = retryCount s
      delay = seconds (2 ^ used)
  in if used >= 3 || now + delay >= sessionEnd s
       then (invalidated, effects)
       else (invalidated {retryCount = used + 1, phaseEnd = Just (now + delay)},
             effects ++ [Transition Backoff])
  where
    isRead ReadReady = True
    isRead _ = False

startRecovery :: Tick -> Session -> Session
startRecovery now s
  | isNothing (recoveryEnd s) = s {recoveryEnd = Just (now + seconds 60)}
  | otherwise = s

stop :: Stop -> Session -> (Session, [Command])
stop reason s =
  (s {phase = Stopped reason, phaseEnd = Nothing, heartbeat = Nothing, activeRead = Nothing,
      completedRead = Nothing, inbox = Seq.empty, dataCount = 0},
   [Close (currentEpoch s) | currentSocket (currentEpoch s) s]
   ++ [CancelRead (ticket job) | Just job <- [activeRead s]]
   ++ [Transition (Stopped reason)])

drain :: Tick -> Session -> (Session, [Command])
drain now = go []
  where
    go out s = case (phase s, Seq.viewl (inbox s)) of
      (Stopped _, _) -> (s, reverse out)
      (_, Seq.EmptyL) -> (s, reverse out)
      (_, entry Seq.:< restOfQueue) ->
        let base = s {inbox = restOfQueue}
            (!updated, effects) = case entry of
              DataMessage raw -> handleMessage now (decodeMessage raw)
                (base {dataCount = dataCount base - 1})
              WriteReady epoch sentPhase -> (written epoch sentPhase base, [])
              ReadReady -> handleRead (base {completedRead = Nothing, activeRead = Nothing})
                (activeRead s) (completedRead s)
        in go (reverse effects ++ out) (finishRecovery updated)

handleMessage :: Tick -> Either MessageError Message -> Session -> (Session, [Command])
handleMessage now parsed s = case (phase s, parsed) of
  (_, Right ProviderError) -> disconnect now PeerError s
  (_, Right (TradeUpdate _ _)) | phase s /= Subscribed -> (s, [])
  (Authorizing, _) | not (writeReady s) -> stop ProtocolRefused s
  (Subscribing, _) | not (writeReady s) -> stop ProtocolRefused s
  (Authorizing, Right (AuthorizationReply (Just Authenticated))) ->
    phaseWrite now Subscribing listenRequest s
  (Authorizing, Right (AuthorizationReply (Just AuthenticateDenied))) -> stop AuthorizationRefused s
  (Subscribing, Right (AuthorizationReply (Just ListenDenied))) -> stop AuthorizationRefused s
  (Subscribing, Right (ListeningReply streams))
    | streams == Just ["trade_updates"] ->
        (s {phase = Subscribed, phaseEnd = Nothing, orders = map dirty (orders s),
            heartbeat = Just (now + seconds 20, Nothing)}, [Transition Subscribed])
    | otherwise -> stop SubscriptionRefused s
  (Subscribed, Right (ListeningReply streams))
    | streams == Just ["trade_updates"] -> (s, [])
    | otherwise -> disconnect now SubscriptionLost s
  (Subscribed, Right (TradeUpdate uid value)) ->
    let (updated, facts) = unzip (map (trade uid value) (orders s))
        next = s {orders = updated}
    in (if any ((== Uncertain) . freshness) updated then startRecovery now next else next,
        [Executed fact | Just fact <- facts])
  (Subscribed, Right OtherStream) -> (s, [])
  (_, Left err) | err `elem` [MessageTooLarge, JsonTooDeep] -> disconnect now ResourceBreach s
  (Subscribed, _) -> disconnect now ProtocolGap s
  (_, _) -> stop ProtocolRefused s
  where
    trade Nothing _ item = (dirty item, Nothing)
    trade (Just uid) value item
      | uid == key item = applyTrade value item
      | otherwise = (item, Nothing)

modifyOrder :: Int -> (Tracked -> Tracked) -> Session -> Session
modifyOrder index f s =
  let (before, after) = splitAt index (orders s)
  in case after of
    item : restOfList -> s {orders = before ++ f item : restOfList}
    [] -> s

handleRead :: Session -> Maybe ReadJob -> Maybe (Bool, ReadResult) -> (Session, [Command])
handleRead s (Just job) (Just (timely, result)) =
  let index = orderIndex job
      orderState = orders s !! index
      current = readEpoch job == currentEpoch s && phase s == Subscribed
             && readGeneration job == generation orderState
      resultStatus = responseStatus result
      block = (if current then modifyOrder index (\item -> item {blocked = True}) s else s, [])
      unchanged = (s, [])
      wrongIdentity value = case orderId value of
        Just actual | Right _ <- order actual Nothing -> current && T.toLower actual /= key orderState
        _ -> False
      success value
        | not (current && timely) = unchanged
        | Just incoming <- snapshot (key orderState) value =
            let (confirmed, discrepancy) = confirm incoming orderState
            in (modifyOrder index (const confirmed) s, [Corrected d | Just d <- [discrepancy]])
        | otherwise = unchanged
  in case result of
    _ | resultStatus == Just 429 -> stop QuotaStopped s
    Right (Success rates value)
      | remaining rates == Just 0 ->
        let (confirmed, effects) = success value
            (stopped, terminal) = stop QuotaStopped confirmed
        in (stopped, effects ++ terminal)
      | wrongIdentity value -> stop IdentityMismatch s
      | otherwise -> success value
    Right (Failure _ Throttled _) -> stop QuotaStopped s
    Right (Failure _ NotFound _) -> block
    Right (Failure _ ServerFailure _) -> unchanged
    Right (Failure _ category _) -> stop (RestRejected category) s
    Left err -> case err of
      TimedOut code -> case code of
        Just 404 -> block
        Nothing -> unchanged
        Just n | n == 200 || n >= 500 && n < 600 -> unchanged
        _ -> stop (LocalReadFailed err) s
      _ -> stop (LocalReadFailed err) s
handleRead s _ _ = (s, [])

finishRecovery :: Session -> Session
finishRecovery s
  | phase s == Subscribed && all ((/= Uncertain) . freshness) (orders s) = s {recoveryEnd = Nothing}
  | otherwise = s

dispatch :: Tick -> Session -> (Session, [Command])
dispatch now s
  | phase s /= Subscribed = (s, [])
  | all ((/= Uncertain) . freshness) (orders s) =
      (s {recoveryEnd = Nothing}, [])
  | Just _ <- activeRead s = (s, [])
  | Just index <- pick, readCount s < 48 =
      if now < allowedReadAt s then (s, [])
      else
        let item = orders s !! index
            number = readCount s + 1
            limit = min (micros production) (absoluteEnd s - now)
            job = ReadJob number (currentEpoch s) index (generation item) limit (now + limit) (request item)
            updated = modifyOrder index (\prior -> prior {attempts = attempts prior + 1}) s
        in (updated {activeRead = Just job, readCount = number, allowedReadAt = now + seconds 1,
                     cursor = (index + 1) `mod` count}, [Get job])
  | otherwise = stop Unresolved s
  where
    count = length (orders s)
    pick = do
      guard (count > 0)
      let (before, after) = splitAt (cursor s) (orders s)
      offset <- findIndex eligible (after ++ before)
      pure ((cursor s + offset) `mod` count)
