-- | One HTTPS request per call to the paper origin. Construct a 'TradingRead'
-- with the pure API, supply 'PaperCredentials' explicitly and inspect both
-- layers of the result. Never log the input, request target or projection.
module Alpaca.Trading.Paper
  ( PaperCredentials, paperCredentials, CredentialError(..)
  , readPaper, PaperError(..)
  ) where

import Alpaca.Trading.Paper.Engine
import Alpaca.Trading.Paper.Response
import Alpaca.Trading.Read (TradingRead, Outcome)

-- | Execute one validated GET at @https://paper-api.alpaca.markets:443@.
-- 'Left' reports a local failure. 'Right' contains the API's final HTTP
-- outcome, including refusals. Stop on failure or exhausted rate hints.
-- No retries, redirects or paging. The total deadline is 30 seconds and
-- successful bodies are limited to 32 MiB. Cancellation propagates.
-- Use a threaded runtime and the system CA bundle described in GUIDE.md.
readPaper :: PaperCredentials -> TradingRead a -> IO (Either PaperError (Outcome a))
readPaper = execute production
