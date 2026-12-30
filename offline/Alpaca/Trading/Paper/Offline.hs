-- | Opt-in synthetic paper order-update replay. This entry point has no
-- credential input or network access. The transcript describes invented
-- orders and a deliberately omitted execution.
module Alpaca.Trading.Paper.Offline (replayOrderUpdates) where

import Alpaca.Trading.Paper.Offline.Replay (report)
import Data.ByteString (ByteString)

-- | Run two scripted recoveries and return their checked transcript.
-- A broken fixture or violated expectation fails the action.
replayOrderUpdates :: IO ByteString
replayOrderUpdates = report
