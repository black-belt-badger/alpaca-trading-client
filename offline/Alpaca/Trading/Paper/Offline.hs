-- | Opt-in synthetic paper order-update replay. This entry point has no
-- credential input. The recovery walkthrough uses loopback only. The transcript describes invented
-- orders and a deliberately omitted execution.
module Alpaca.Trading.Paper.Offline (replayOrderUpdates, recoverOrder, Recovery(..)) where

import Alpaca.Trading.Paper.Offline.Loopback (Recovery(..), isolated, loopback)
import System.Timeout (timeout)
import Alpaca.Trading.Paper.Offline.Replay (report)
import Data.ByteString (ByteString)

-- | Run two scripted recoveries and return their checked transcript.
-- A broken fixture or violated expectation fails the action.
replayOrderUpdates :: IO ByteString
replayOrderUpdates = report

-- | Drop a scripted paper stream and read the order again after reconnect.
-- Requires Linux with only loopback in the current network namespace.
recoverOrder :: IO Recovery
recoverOrder = do
  isolated
  outcome <- timeout 10000000 (loopback False)
  maybe (fail "loopback recovery timed out") pure outcome
