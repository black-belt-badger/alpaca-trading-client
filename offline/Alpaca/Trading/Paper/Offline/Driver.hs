{-# LANGUAGE ScopedTypeVariables #-}
module Alpaca.Trading.Paper.Offline.Driver
  ( withDriver, Driver, Transport(..), scriptedTransport, Operation(..), ReadInput(..)
  , executeEffects, resolveRead, readDeadline, awaitWrite, wireInbox, joinControlWrite, joinPublished, mailbox, Mailbox
  , publish, publishPong, publishCompletion, sample, samplePriority, discardSocket, retireCompletion, takeMessage
  ) where

import Alpaca.Trading.Paper.Offline.PeerWire (fixtureRead)
import Alpaca.Trading.Paper.Offline.Session
import Alpaca.Trading.Paper.Response (PaperError(TimedOut))
import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (Async, async, asyncWithUnmask, cancel, poll, wait)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, bracket, finally, fromException, mask_, throwIO, tryJust)
import Control.Monad (foldM, unless, void, when)
import qualified Data.ByteString as B
import Data.IORef
import qualified Data.Sequence as Seq
import Data.Sequence ((|>))
import System.Timeout (timeout)

data Operation = Wrote | Pending (IO ())

data Transport = Transport
  { openPeer :: Epoch -> Tick -> Maybe (IO Input)
  , sendPeer :: Epoch -> Tick -> B.ByteString -> IO Operation
  , pingPeer :: Epoch -> Int -> Tick -> IO Operation
  , closePeer :: Epoch -> IO ()
  , readPeer :: Maybe (ReadJob -> IORef (Maybe Int) -> IO ReadResult)
  , setPeerClock :: Tick -> IO ()
  , peerSignals :: IO [Input]
  , peerDrain :: IO [Input]
  , publishRead :: Maybe (Input -> IO ())
  , retireRead :: Int -> IO [Input]
  , peerMailbox :: Maybe Mailbox
  }

scriptedTransport :: Transport
scriptedTransport = Transport
  { openPeer = \_ _ -> Nothing
  , sendPeer = \_ _ _ -> pure Wrote
  , pingPeer = \_ _ _ -> pure Wrote
  , closePeer = const (pure ())
  , readPeer = Nothing
  , setPeerClock = const (pure ())
  , peerSignals = pure []
  , peerDrain = pure []
  , publishRead = Nothing
  , retireRead = const (pure [])
  , peerMailbox = Nothing
  }

data ReadInput = Raw B.ByteString | Typed ReadResult | ReadExpired

data Worker = Worker ReadJob (MVar ReadInput) (IORef (Maybe Int)) (Async ReadResult)
data WriteWorker = WriteWorker (Maybe (Epoch, Phase)) (Async ())
type Writing = IORef (Maybe WriteWorker)
data Driver = Driver Transport (IORef (Maybe Epoch)) (IORef (Maybe Worker)) Writing Mailbox

wireInbox :: Driver -> Mailbox
wireInbox (Driver _ _ _ _ box) = box

withDriver :: Transport -> (Driver -> IO a) -> IO a
withDriver transport = bracket create destroy
  where
    create = Driver transport <$> newIORef Nothing <*> newIORef Nothing <*> newIORef Nothing
                              <*> maybe mailbox pure (peerMailbox transport)
    destroy (Driver peer socket worker writing _) = do
      current <- readIORef socket
      (stopWriting writing >> mapM_ (closePeer peer) current)
        `finally` (takeWorker worker >>= mapM_ (cancelWorker peer))

executeEffects :: Driver -> Tick -> Session -> [Command] -> IO Session
executeEffects (Driver peer socket worker writing box) now state commands = do
  reapWrite writing
  currentWorker <- readIORef worker
  case currentWorker of
    Just (Worker job _ _ running)
      | ticket job `notElem` [number | CancelRead number <- commands]
      , Just (ticket job) /= (ticket <$> activeRead state) -> do
          done <- poll running
          case done of
            Just _ -> retireRead peer (ticket job) >> writeIORef worker Nothing
            Nothing -> fail "unconsumed synthetic read worker"
    _ -> pure ()
  foldM act state commands
  where
    act s (Open epoch due) = do
      current <- readIORef socket
      unless (current == Nothing) (fail "overlapping synthetic sockets")
      writeIORef socket (Just epoch)
      -- Only the driver publishes the upgrade result, once the open action
      -- (including socket ownership transfer) has returned within its budget.
      mapM_ (startWorker epoch due (Just Connecting) PhaseTimeout . fmap Just)
        (openPeer peer epoch due)
      pure s
    act s (Send epoch sentPhase due bytes) = do
      requireSocket epoch
      -- The reducer has already applied stop, loss and deadline priority.
      -- Retire the matching open worker before starting authorization.
      when (sentPhase == Authorizing) (joinWrite writing (epoch, Connecting))
      start s epoch due (Just sentPhase) PhaseTimeout (sendPeer peer epoch due bytes)
    act s (Ping epoch token due) = do
      requireSocket epoch
      start s epoch due Nothing HeartbeatLost (pingPeer peer epoch token due)
    act s (Close epoch) = do
      requireSocket epoch
      stopWriting writing
      closePeer peer epoch `finally` discardSocket box epoch
      writeIORef socket Nothing
      pure s
    act s (Get job) = mask_ $ do
      existing <- readIORef worker
      case existing of
        Just _ -> fail "overlapping synthetic GET workers"
        Nothing -> do
          answer <- newEmptyMVar
          status <- newIORef Nothing
          running <- async $ case readPeer peer of
            Just fetch -> do
              outcome <- fetch job status
              mapM_ (\post -> post (Completed (ticket job) outcome)) (publishRead peer)
              pure outcome
            Nothing -> do
              input <- takeMVar answer
              case input of
                Typed result -> pure result
                ReadExpired -> Left . TimedOut <$> readIORef status
                Raw bytes -> do
                  source <- newIORef bytes
                  let pull = atomicModifyIORef' source (\unread -> (B.empty, unread))
                  fixtureRead job status pull (pure False)
          writeIORef worker (Just (Worker job answer status running))
          pure s
    act s (CancelRead ticketId) = mask_ $ do
      existing <- takeWorker worker
      case existing of
        Just owner@(Worker job _ _ _) | ticket job == ticketId -> cancelWorker peer owner
        _ -> fail "unexpected synthetic read cancellation"
      pure s
    act s _ = pure s
    start s epoch due sentPhase expired operation = do
      status <- operation
      case status of
        Wrote
          | Just _ <- peerMailbox peer -> do
              mapM_ (void . publish box epoch . ControlWritten epoch) sentPhase
              pure s
          | otherwise -> pure (maybe s (\sent -> written epoch sent s) sentPhase)
        Pending action -> do
          startWorker epoch due sentPhase expired (action >> pure (ControlWritten epoch <$> sentPhase))
          pure s
    startWorker epoch due ownerPhase expired action = mask_ $ do
      previous <- readIORef writing
      unless (maybe True (const False) previous) (fail "overlapping synthetic wire operations")
      running <- asyncWithUnmask $ \unmask -> do
        result <- tryJust synchronous (unmask (timeout (max 1 (due - now)) action))
        let post = void . publish box epoch
        case result of
          Left _ -> post (Lost epoch TransportLost)
          Right Nothing -> post (Lost epoch expired)
          Right (Just notification) -> mapM_ post notification
      writeIORef writing (Just (WriteWorker (fmap (\owner -> (epoch, owner)) ownerPhase) running))
    synchronous err
      | Just (_ :: SomeAsyncException) <- fromException err = Nothing
      | otherwise = Just err
    requireSocket expected = do
      actual <- readIORef socket
      unless (actual == Just expected) (fail "unexpected synthetic socket action")

takeWorker :: IORef (Maybe Worker) -> IO (Maybe Worker)
takeWorker ref = atomicModifyIORef' ref (\worker -> (Nothing, worker))

cancelWorker :: Transport -> Worker -> IO ()
cancelWorker peer (Worker job _ _ running) = cancel running `finally` void (retireRead peer (ticket job))

resolveRead :: Driver -> Int -> ReadInput -> IO [Input]
resolveRead (Driver peer _ worker _ _) ticketId input = do
  existing <- readIORef worker
  case existing of
    Just (Worker job answer status running) | ticket job == ticketId -> do
      case input of
        ReadExpired | Just _ <- readPeer peer ->
          retire job running (CompletedAt (readDue job) ticketId . Left . TimedOut <$> readIORef status)
        Typed fallback | Just _ <- readPeer peer ->
          retire job running (pure (Completed ticketId fallback))
        _ -> do
          putMVar answer input
          outcome <- wait running
          pure [Completed ticketId outcome]
    _ -> fail "unexpected synthetic GET completion"
  where
    retire job running fallback = do
      -- Joining the worker also joins the parser inside its one-shot deadline.
      -- A parser that has not posted a result can still have seen a final status.
      cancel running
      retired <- retireRead peer ticketId
      case retired of
        [] -> do
          ready <- peerDrain peer
          completion <- fallback
          pure (ready ++ [completion])
        arrivals -> pure (map (stamp job) arrivals)
    stamp job (Completed number posted) = CompletedAt (readDue job) number posted
    stamp _ inputValue = inputValue

stopWriting :: Writing -> IO ()
stopWriting ref = do
  previous <- atomicModifyIORef' ref (\current -> (Nothing, current))
  mapM_ (\(WriteWorker _ running) -> cancel running) previous

reapWrite :: Writing -> IO ()
reapWrite ref = do
  previous <- readIORef ref
  mapM_ (\(WriteWorker _ running) -> poll running >>= mapM_ finish) previous
  where
    finish outcome = either throwIO (const (writeIORef ref Nothing)) outcome

awaitWrite :: Driver -> IO ()
awaitWrite (Driver _ _ _ ref _) = waitWrite ref (const True)

joinWrite :: Writing -> (Epoch, Phase) -> IO ()
joinWrite ref identity = waitWrite ref (== Just identity)

waitWrite :: Writing -> (Maybe (Epoch, Phase) -> Bool) -> IO ()
waitWrite ref matches = do
  previous <- readIORef ref
  case previous of
    Just (WriteWorker owner running) | matches owner -> do
      wait running
      writeIORef ref Nothing
    _ -> pure ()

readDeadline :: Session -> Maybe (Int, Tick)
readDeadline s = (\job -> (ticket job, readDue job)) <$> activeRead s

-- The reader and control writer publish into the same queue. Control
-- markers do not consume the bounded frame allowance. Only one write can
-- be active. A separate slot holds the single read result.
data Queued = SocketData Epoch Input | Written Epoch Phase | Completion
data Mailbox = Mailbox (TVar (Seq.Seq Queued, Int)) (TMVar Input) (TMVar Input)
                       (TVar (Maybe Input))

mailbox :: IO Mailbox
mailbox = atomically (Mailbox <$> newTVar (Seq.empty, 0) <*> newEmptyTMVar
                             <*> newEmptyTMVar <*> newTVar Nothing)

publish :: Mailbox -> Epoch -> Input -> IO Bool
publish (Mailbox queue completion loss pong) epoch input = atomically $ case input of
  Lost _ _ -> tryPutTMVar loss input >> pure False
  Pong _ _ _ -> rememberPong pong input >> pure True
  ControlWritten owner sentPhase -> do
    modifyTVar' queue (\(xs, n) -> (xs |> Written owner sentPhase, n))
    pure True
  Completed _ _ -> putCompletion queue completion input
  CompletedAt _ _ _ -> putCompletion queue completion input
  _ -> do
    (xs, count) <- readTVar queue
    if count >= 64 then void (tryPutTMVar loss (Lost epoch QueueFull)) >> pure False
      else writeTVar queue (xs |> SocketData epoch input, count + 1) >> pure True

putCompletion :: TVar (Seq.Seq Queued, Int) -> TMVar Input -> Input -> STM Bool
putCompletion queue slot input = do
  accepted <- tryPutTMVar slot input
  if accepted then modifyTVar' queue (\(xs, n) -> (xs |> Completion, n)) >> pure True
    else pure False

publishCompletion :: Mailbox -> TVar Tick -> Input -> IO Bool
publishCompletion (Mailbox queue slot _ _) clock (Completed number result) = atomically $ do
  tick <- readTVar clock
  putCompletion queue slot (CompletedAt tick number result)
publishCompletion _ _ _ = pure False

publishPong :: Mailbox -> TVar Tick -> Epoch -> Int -> IO ()
publishPong (Mailbox _ _ _ pong) clock epoch token = atomically $ do
  tick <- readTVar clock
  rememberPong pong (Pong epoch token tick)

rememberPong :: TVar (Maybe Input) -> Input -> STM ()
rememberPong slot input = do
  prior <- readTVar slot
  case (prior, input) of
    (Just (Pong old token early), Pong epoch current tick)
      | old == epoch, token == current, early <= tick -> pure ()
    _ -> writeTVar slot (Just input)

sample :: Mailbox -> IO [Input]
sample box = atomically $ do
  priority <- prioritySignals box
  let drain = ((:) <$> takeOrdinary box <*> drain) `orElse` pure []
  ordinary <- drain
  pure (priority ++ ordinary)

samplePriority :: Mailbox -> IO [Input]
samplePriority = atomically . prioritySignals

prioritySignals :: Mailbox -> STM [Input]
prioritySignals box@(Mailbox queue completion loss pong) = do
  dropped <- tryTakeTMVar loss
  control <- readTVar pong
  writeTVar pong Nothing
  case dropped of
    Just signal@(Lost epoch _) -> do
      purge box epoch
      ready <- tryTakeTMVar completion
      modifyTVar' queue (\(xs, n) -> (Seq.filter isOrdinary xs, n))
      pure (signal : [result | Just result <- [ready]])
    _ -> pure [signal | Just signal <- [control]]

isOrdinary :: Queued -> Bool
isOrdinary Completion = False
isOrdinary _ = True

frameCount :: Seq.Seq Queued -> Int
frameCount = length . Seq.filter isFrame
  where
    isFrame (SocketData _ _) = True
    isFrame _ = False

discardSocket :: Mailbox -> Epoch -> IO ()
discardSocket box epoch = atomically (purge box epoch)

purge :: Mailbox -> Epoch -> STM ()
purge (Mailbox queue _ loss pong) epoch = do
  modifyTVar' queue $ \(xs, _) ->
    let retained = Seq.filter keep xs
    in (retained, frameCount retained)
  signaled <- tryReadTMVar loss
  case signaled of
    Just (Lost old _) | old == epoch -> void (tryTakeTMVar loss)
    _ -> pure ()
  current <- readTVar pong
  case current of
    Just (Pong old _ _) | old == epoch -> writeTVar pong Nothing
    _ -> pure ()
  where
    keep (SocketData old _) = old /= epoch
    keep (Written old _) = old /= epoch
    keep Completion = True

-- After joining the worker, take a raced completion together with data
-- published ahead of it. Later ordinary data remains in the queue.
retireCompletion :: Mailbox -> Int -> IO [Input]
retireCompletion box@(Mailbox queue completion _ _) number = atomically $ do
  ready <- tryReadTMVar completion
  case ready of
    Just input | matches input -> do
      urgent <- prioritySignals box
      remaining <- tryTakeTMVar completion
      case remaining of
        Nothing -> pure urgent
        Just published -> do
          (xs, count) <- readTVar queue
          let (prefix, marker) = Seq.spanl isOrdinary xs
              after = Seq.drop 1 marker
              preceding = foldr prepend [] prefix
          writeTVar queue (after, count - frameCount prefix)
          pure (urgent ++ preceding ++ [published])
    _ -> pure []
  where
    prepend (SocketData _ payload) rest = payload : rest
    prepend (Written epoch sentPhase) rest = ControlWritten epoch sentPhase : rest
    prepend Completion rest = rest
    matches (Completed ticketId _) = ticketId == number
    matches (CompletedAt _ ticketId _) = ticketId == number
    matches _ = False

takeMessage :: Mailbox -> IO Input
takeMessage box@(Mailbox _ _ loss pong) = atomically $
  readTMVar loss `orElse` takePong `orElse` takeOrdinary box
  where
    takePong = do
      current <- readTVar pong
      case current of
        Just matching -> writeTVar pong Nothing >> pure matching
        Nothing -> retry

takeOrdinary :: Mailbox -> STM Input
takeOrdinary (Mailbox queue completion _ _) = do
  (xs, count) <- readTVar queue
  case Seq.viewl xs of
    Seq.EmptyL -> retry
    SocketData _ payload Seq.:< remaining ->
      writeTVar queue (remaining, count - 1) >> pure payload
    Written epoch sentPhase Seq.:< remaining ->
      writeTVar queue (remaining, count) >> pure (ControlWritten epoch sentPhase)
    Completion Seq.:< remaining ->
      writeTVar queue (remaining, count) >> takeTMVar completion

joinControlWrite :: Driver -> Input -> IO ()
joinControlWrite (Driver _ _ _ writing _) (ControlWritten epoch sentPhase) =
  joinWrite writing (epoch, sentPhase)
joinControlWrite _ _ = pure ()

joinPublished :: Driver -> Input -> IO Input
joinPublished (Driver _ _ worker _ _) input = case input of
  Completed number _ -> join number
  CompletedAt _ number _ -> join number
  _ -> pure input
  where
    join number = do
      current <- readIORef worker
      case current of
        Just (Worker job _ _ running) | ticket job == number -> wait running >> pure input
        _ -> pure input
