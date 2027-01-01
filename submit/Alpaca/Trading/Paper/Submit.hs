-- | Opt-in paper writes. A call may place a paper order. Reserve a
-- unique client ID first and never resubmit on ambiguity or cancellation.
module Alpaca.Trading.Paper.Submit
  ( Submission(..), Source(..), submitPaper, trackPaper, replacePaper, recoverReplacementPaper
  , cancelPaper, refreshCancellationPaper ) where

import Alpaca.Trading.OrderLifecycle
  ( DayLimitBuy, Observation, submissionBody, submissionClientId
  , submissionDenied, submissionEvidence, submissionLookup
  , TrackedOrder, trackOrder, trackedId, Replacement, replacementBody, replacementOriginal
  , replacementId, confirmReplacement, replacementLookup, recoverReplacement
  , WriteReceipt(..), Settlement(..), validOrderId
  , cancelEligible, cancellationEvidence, cancellationResult, trackedObservation
  , observedStatus, Status(PendingCancel) )
import Alpaca.Trading.Paper.Dispatch (approved, host)
import Alpaca.Trading.Paper.Engine (PaperCredentials(..), deadlineWithStatus, withPaperTLS)
import Alpaca.Trading.Paper.Response
import Alpaca.Trading.Read (target)
import Control.Exception (throwIO)
import Control.Monad (unless, when)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as L
import Data.IORef
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import qualified Network.TLS as TLS

-- | Origin of the matching observation.
data Source = FromSubmission | FromLookup deriving (Eq, Show)

-- | A snapshot is evidence at one instant. Inspect its lifecycle status,
-- which can itself be rejected. Unresolved orders may still fill.
data Submission
  = SubmissionNotSent
  | SubmissionDenied
  | SubmissionUnresolved
  | Observed Source Text Observation
  deriving Eq

-- | Send at most one POST, followed by at most one reconciliation GET.
-- Each attempt has a separate 30 second deadline. Cancellation propagates.
-- No persistence or cross-call deduplication. Use a threaded runtime.
submitPaper :: PaperCredentials -> DayLimitBuy -> IO Submission
submitPaper keys buy = do
  sent <- newIORef False
  final <- newIORef Nothing
  answer <- exchange recoverable final (writeIORef sent True) post
  case answer of
    Right (code,hs,bytes)
      | submissionDenied code bytes -> pure SubmissionDenied
      | Just seen <- observe FromSubmission code bytes -> pure seen
      | recoverable code && permitsLookup hs -> reconcile
      | otherwise -> pure SubmissionUnresolved
    Left _ -> do
      attempted <- readIORef sent
      status <- readIORef final
      if not attempted then pure SubmissionNotSent
      else case status of
        Nothing -> reconcile
        -- Incomplete framing after a final status can hide throttling.
        Just _ -> pure SubmissionUnresolved
  where
    body = submissionBody buy
    post = prefix "POST /v2/orders" <> auth keys <> "Content-Type: application/json\r\nContent-Length: " <>
      B.pack (show (B.length body)) <> "\r\n\r\n" <> body
    observe via 200 bytes = uncurry (Observed via) <$> submissionEvidence buy bytes
    observe _ _ _ = Nothing
    recoverable code = code `elem` [200,403,422] || (code >= 500 && code < 600)
    reconcile = do
      let request = submissionLookup buy
          unsigned = prefix ("GET " <> encodeUtf8 (target request))
          expected = "/v2/orders:by_client_order_id?client_order_id=" <> submissionClientId buy
      if target request /= expected || not (approved request unsigned)
        then pure SubmissionUnresolved
        else do
          final <- newIORef Nothing
          result <- exchange recoverable final (pure ()) (unsigned <> auth keys <> "\r\n")
          pure $ case result of
            Right (code,_,bytes) | Just seen <- observe FromLookup code bytes -> seen
            _ -> SubmissionUnresolved

type Reply = (Int, [(B.ByteString,B.ByteString)], B.ByteString)

limits :: Limits
limits = production { maxBody = 65536 }
prefix :: B.ByteString -> B.ByteString
prefix line = line <> " HTTP/1.1\r\nHost: " <> host <>
  "\r\nConnection: close\r\nAccept-Encoding: identity\r\n"
auth :: PaperCredentials -> B.ByteString
auth (Credentials key secret) = "APCA-API-KEY-ID: " <> key <> "\r\nAPCA-API-SECRET-KEY: " <> secret <> "\r\n"

permitsLookup :: [(B.ByteString,B.ByteString)] -> Bool
permitsLookup hs = lookup "retry-after" hs == Nothing &&
  case [v | ("x-ratelimit-remaining",v) <- hs] of
    [] -> True
    [v] -> B.all (\c -> c >= '0' && c <= '9') v && B.any (/= '0') v
    _ -> False

exchange :: (Int -> Bool) -> IORef (Maybe Int) -> IO () -> B.ByteString -> IO (Either PaperError Reply)
exchange want final mark request = deadlineWithStatus limits final $ withPaperTLS $ \ctx -> do
  let pull = do
        bytes <- TLS.recvData ctx
        when (B.null bytes) $ do
          clean <- TLS.closeNotifyReceived ctx
          unless clean (readIORef final >>= throwIO . InvalidResponse)
        pure bytes
      queued = either (const False) (not . B.null) <$> TLS.recvDataWith ctx (pure ())
  _ <- mark
  TLS.sendData ctx (L.fromStrict request)
  framedResponse want limits final pull queued

-- Internal constructors restrict the signed request to the fixed order path.
data Operation = Lookup | Patch B.ByteString | Delete

orderRequest :: PaperCredentials -> Text -> Operation -> IO (Either WriteReceipt Reply)
orderRequest keys uid op
  | not (validOrderId uid) = pure (Left NotDispatched)
  | otherwise = do
      sent <- newIORef False
      final <- newIORef Nothing
      result <- exchange want final (writeIORef sent True) request
      case result of
        Right reply -> pure (Right reply)
        Left _ -> do
          attempted <- readIORef sent
          pure (Left (if attempted then OutcomeUnknown else NotDispatched))
  where
    want code = code == 200 || code == 204 || code == 422
    request = prefix (verb <> " /v2/orders/" <> encodeUtf8 uid) <> auth keys <> entity
    (verb,entity) = case op of
      Lookup -> ("GET","\r\n")
      Delete -> ("DELETE","\r\n")
      Patch body -> ("PATCH","Content-Type: application/json\r\nContent-Length: " <>
        B.pack (show (B.length body)) <> "\r\n\r\n" <> body)

-- | Read an original by UUID and bind it to its expected client ID and
-- immutable terms. Stop if evidence is unusable or the rate budget is spent.
trackPaper :: PaperCredentials -> DayLimitBuy -> Text -> IO (Maybe TrackedOrder)
trackPaper keys buy uid = do
  reply <- orderRequest keys uid Lookup
  pure $ case reply of
    Right (200,hs,bytes) | permitsLookup hs -> trackOrder buy uid bytes
    _ -> Nothing

-- | One PATCH, then at most one GET per order. A successful response names
-- the candidate but does not establish an effective replacement. Nothing
-- means no usable pair. Check settlement even when both snapshots are
-- present, since a later fill may leave chronology unresolved. Never retry.
replacePaper :: PaperCredentials -> Replacement
             -> IO (WriteReceipt, Maybe (Settlement, TrackedOrder, TrackedOrder))
replacePaper keys change = do
  let old = trackedId (replacementOriginal change)
  answer <- orderRequest keys old (Patch (replacementBody change))
  case answer of
    Left receipt -> pure (receipt,Nothing)
    Right (200,headers,ack) | Just new <- replacementId change ack -> do
      pair <- if permitsLookup headers then verify old new ack else pure Nothing
      pure (ReplaceAcknowledged old new,pair)
    _ -> pure (OutcomeUnknown,Nothing)
  where
    verify old new ack = do
      prior <- orderRequest keys old Lookup
      case prior of
        Right (200,headers,before) | permitsLookup headers -> do
          successor <- orderRequest keys new Lookup
          pure $ case successor of
            Right (200,_,after) -> confirmReplacement change ack before after
            _ -> Nothing
        _ -> pure Nothing

-- | Recover a lost PATCH reply without sending a write. Read the
-- original by UUID and the candidate by its reserved client order ID.
recoverReplacementPaper :: PaperCredentials -> Replacement
                        -> IO (Maybe (Settlement, TrackedOrder, TrackedOrder))
recoverReplacementPaper keys change = do
  let old = trackedId (replacementOriginal change)
      request = replacementLookup change
      unsigned = prefix ("GET " <> encodeUtf8 (target request))
  before <- orderRequest keys old Lookup
  case before of
    Right (200,hs,oldBytes) | permitsLookup hs && approved request unsigned -> do
      final <- newIORef Nothing
      result <- exchange (== 200) final (pure ()) (unsigned <> auth keys <> "\r\n")
      pure $ case result of
        Right (200,_,newBytes) -> recoverReplacement change oldBytes newBytes
        _ -> Nothing
    _ -> pure Nothing

-- | Recheck an open or pending order after an interrupted DELETE.
-- One GET only. No cancellation receipt is inferred.
refreshCancellationPaper :: PaperCredentials -> TrackedOrder -> IO (Maybe TrackedOrder)
refreshCancellationPaper keys prior = do
  responseBytes <- orderRequest keys (trackedId prior) Lookup
  pure $ case responseBytes of
    Right (200,_,bytes) -> cancellationEvidence prior bytes
    _ -> Nothing

-- | Attempt one DELETE for an eligible tracked order. A 204 is only an
-- acknowledgement. A 422 refuses the request. In either case, verify state
-- by GET, allowing a second GET only for pending cancellation. The last
-- matching snapshot is retained even when the outcome remains unresolved.
cancelPaper :: PaperCredentials -> TrackedOrder -> IO (WriteReceipt, Settlement, TrackedOrder)
cancelPaper keys initial
  | not (cancelEligible initial) = pure (NotDispatched,Unresolved,initial)
  | otherwise = do
      answer <- orderRequest keys uid Delete
      case answer of
        Left receipt -> pure (receipt,Unresolved,initial)
        Right (204,hs,_) -> reconcile (CancelAcknowledged uid) hs
        Right (422,hs,_) -> reconcile (RequestRejected 422) hs
        _ -> pure (OutcomeUnknown,Unresolved,initial)
  where
    uid = trackedId initial
    reconcile receipt headers
      | permitsLookup headers = check receipt True initial
      | otherwise = pure (receipt,Unresolved,initial)
    check receipt first prior = do
      answer <- orderRequest keys uid Lookup
      case answer of
        Right (200,hs,bytes) | Just current <- cancellationEvidence prior bytes ->
          if first && permitsLookup hs && observedStatus (trackedObservation current) == PendingCancel
            then check receipt False current
            else pure (receipt,cancellationResult current,current)
        _ -> pure (receipt,Unresolved,prior)
