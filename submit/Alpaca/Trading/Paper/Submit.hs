-- | Opt-in paper writes. A call may place a paper order. Reserve a
-- unique client ID first and never resubmit on ambiguity or cancellation.
module Alpaca.Trading.Paper.Submit
  ( Submission(..), Source(..), submitPaper ) where

import Alpaca.Trading.OrderLifecycle
  ( DayLimitBuy, Observation, submissionBody, submissionClientId
  , submissionDenied, submissionEvidence, submissionLookup )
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
submitPaper (Credentials key secret) buy = do
  sent <- newIORef False
  final <- newIORef Nothing
  answer <- exchange final (writeIORef sent True) post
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
    limits = production { maxBody = 65536 }
    prefix line = line <> " HTTP/1.1\r\nHost: " <> host <>
      "\r\nConnection: close\r\nAccept-Encoding: identity\r\n"
    auth = "APCA-API-KEY-ID: " <> key <> "\r\nAPCA-API-SECRET-KEY: " <> secret <> "\r\n"
    body = submissionBody buy
    post = prefix "POST /v2/orders" <> auth <> "Content-Type: application/json\r\nContent-Length: " <>
      B.pack (show (B.length body)) <> "\r\n\r\n" <> body
    observe via 200 bytes = uncurry (Observed via) <$> submissionEvidence buy bytes
    observe _ _ _ = Nothing
    recoverable code = code `elem` [200,403,422] || (code >= 500 && code < 600)
    permitsLookup hs = lookup "retry-after" hs == Nothing &&
      case [v | ("x-ratelimit-remaining",v) <- hs] of
        [] -> True
        [v] -> B.all (\c -> c >= '0' && c <= '9') v && B.any (/= '0') v
        _ -> False
    reconcile = do
      let request = submissionLookup buy
          unsigned = prefix ("GET " <> encodeUtf8 (target request))
          expected = "/v2/orders:by_client_order_id?client_order_id=" <> submissionClientId buy
      if target request /= expected || not (approved request unsigned)
        then pure SubmissionUnresolved
        else do
          final <- newIORef Nothing
          result <- exchange final (pure ()) (unsigned <> auth <> "\r\n")
          pure $ case result of
            Right (code,_,bytes) | Just seen <- observe FromLookup code bytes -> seen
            _ -> SubmissionUnresolved
    exchange final mark request = deadlineWithStatus limits final $ withPaperTLS $ \ctx -> do
      let pull = do
            bytes <- TLS.recvData ctx
            when (B.null bytes) $ do
              clean <- TLS.closeNotifyReceived ctx
              unless clean (readIORef final >>= throwIO . InvalidResponse)
            pure bytes
          queued = either (const False) (not . B.null) <$> TLS.recvDataWith ctx (pure ())
      _ <- mark
      TLS.sendData ctx (L.fromStrict request)
      framedResponse (`elem` [200,403]) limits final pull queued
