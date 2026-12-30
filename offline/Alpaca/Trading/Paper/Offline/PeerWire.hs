{-# LANGUAGE BangPatterns #-}
module Alpaca.Trading.Paper.Offline.PeerWire
  ( Pull, Upgrade(..), FrameError(..), PeerMessage(..), Receiver(nextPeer), upgrade, upgradeInput, receive
  , fixtureRead, fixtureExchange
  ) where

import Alpaca.Trading.Orders (Order)
import Alpaca.Trading.Read (Outcome)
import Alpaca.Trading.Paper.Engine (deadlineWithStatus)
import Alpaca.Trading.Paper.Offline.Session (Epoch, Input(..), ReadJob(..), ReadResult)
import Alpaca.Trading.Paper.Response (Limits(..), production, response)
import Alpaca.Trading.TradeUpdates (messageBytes)
import Data.Bits ((.&.), shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (isDigit, toLower)
import Data.IORef (IORef)
import Data.Word (Word8)

-- This seam reads from an already supplied invented byte source. It
-- requests only bytes allowed by the active header/fragment budget.
type Pull = Int -> IO B.ByteString

data Upgrade = Accepted | UpgradeQuota | UpgradeInvalid | UpgradeLimit deriving (Eq, Show)
data FrameError = EndOfPeer | FrameProtocol | FrameLimit deriving (Eq, Show)
data PeerMessage = JsonMessage B.ByteString | PeerPong B.ByteString
                 | PeerPing B.ByteString | PeerClose deriving (Eq, Show)

upgrade :: Pull -> IO Upgrade
upgrade pull = start 16384 0
  where
    start remaining count = do
      first <- readLine remaining False
      case first of
        Right (line, budget)
          | Just code <- status line -> headers code budget count []
        Right _ -> pure UpgradeInvalid
        Left failure -> pure failure
    readLine budget finalOnly = go 0 []
      where
        go n bytes
          | n >= budget || n >= (4096 :: Int) = pure (Left UpgradeLimit)
          | otherwise = do
              part <- pull 1
              case B.uncons part of
                Just (10, end) | B.null end -> pure $ case bytes of
                  13 : content -> Right (B.pack (reverse content), budget - n - 1)
                  _ -> Left UpgradeInvalid
                Just (c, end) | B.null end
                  , n < 4094 || c == 13 && n == 4094
                  , not finalOnly || n == 0 && c == 13 -> go (n + 1) (c : bytes)
                Just (_, end) | B.null end -> pure (Left UpgradeLimit)
                _ -> pure (Left UpgradeInvalid)
    status line = do
      suffix <- C.stripPrefix "HTTP/1.1 " line
      let (code, reason) = C.splitAt 3 suffix
      if C.length code == 3 && C.all isDigit code && " " `C.isPrefixOf` reason
         && B.all validField reason
        then Just code
        else Nothing
    headers :: B.ByteString -> Int -> Int -> [(B.ByteString, B.ByteString)] -> IO Upgrade
    headers code budget count fields = do
      field <- readLine budget (count == 64)
      case field of
        Left failure -> pure failure
        Right ("", left)
          | "1" `B.isPrefixOf` code && code /= "101" ->
              if any ((`elem` ["content-length", "transfer-encoding"]) . fst) fields
                then pure UpgradeInvalid
                else start left count
          | otherwise -> pure (verify code fields)
        Right (line, left)
          | Just pair <- fieldPair line -> headers code left (count + 1) (pair : fields)
          | otherwise -> pure UpgradeInvalid
    fieldPair line = do
      let (name, suffix) = C.break (== ':') line
      (_, raw) <- C.uncons suffix
      if C.null name || not (C.all isToken name) || not (B.all validField raw)
        then Nothing
        else Just (C.map toLower name, trim raw)
    trim = C.dropWhileEnd isOws . C.dropWhile isOws
    isOws c = c == ' ' || c == '\t'
    isToken c = c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z'
             || isDigit c || c `elem` ("!#$%&'*+-.^`_|~" :: String)
    validField c = c == 9 || c >= 32 && c /= 127
    verify "429" _ = UpgradeQuota
    verify "101" hs
      | tokens "upgrade" == ["websocket"]
      , "upgrade" `elem` tokens "connection"
      , values "sec-websocket-accept" == ["hqrDPGlS0qI6a1yXaNVAHsTjkK4="]
      , null (values "sec-websocket-extensions")
      , null (values "sec-websocket-protocol")
      , null (values "content-length")
      , null (values "transfer-encoding") = Accepted
      where
        values key = [value | (name, value) <- hs, name == key]
        tokens key = [C.map toLower (trim part) | value <- values key, part <- C.split ',' value]
    verify _ _ = UpgradeInvalid

-- A final refusal or policy failure terminates the upgrade attempt.
-- A socket interruption is handled separately as transport loss.
upgradeInput :: Epoch -> Pull -> IO Input
upgradeInput epoch pull = do
  result <- upgrade pull
  pure $ case result of
    Accepted -> Upgraded epoch
    UpgradeQuota -> UpgradeThrottled epoch
    UpgradeInvalid -> ConnectRefused epoch
    UpgradeLimit -> ConnectRefused epoch

-- Return one peer message and a continuation for the same connection.
-- An interleaved control frame holds the partial data message in that
-- continuation. After loss the coordinator discards the continuation.
receive :: Pull -> IO (Either FrameError (PeerMessage, Receiver))
receive = receiveWith Nothing 0 0 []

newtype Receiver = Receiver
  { nextPeer :: IO (Either FrameError (PeerMessage, Receiver)) }

receiveWith :: Maybe Word8 -> Int -> Int -> [B.ByteString] -> Pull
            -> IO (Either FrameError (PeerMessage, Receiver))
receiveWith initialKind initialCount initialBytes initialParts pull =
  go initialKind initialCount initialBytes initialParts
  where
    go kind !count !consumed parts = do
      header <- exact pull 2
      case header of
        Left failure -> pure (Left failure)
        Right bytes ->
          let first = B.index bytes 0
              second = B.index bytes 1
              op = first .&. 15
              final = first .&. 128 /= 0
              tiny = second .&. 127
              control = op >= 8
              validOp = case (kind, op) of
                (_, c) | c `elem` [8, 9, 10] -> final && tiny <= 125
                (Nothing, c) -> c `elem` [1, 2]
                (Just _, c) -> c == 0
          in if first .&. 112 /= 0 || second .&. 128 /= 0 || not validOp
             then pure (Left FrameProtocol)
             else do
               size <- lengthOf tiny
               case size of
                 Left failure -> pure (Left failure)
                 Right n | not control && (count >= 64 || n > fromIntegral (messageBytes - consumed)) ->
                     pure (Left FrameLimit)
                 Right n -> do
                   payload <- exact pull (fromIntegral n)
                   case payload of
                     Left failure -> pure (Left failure)
                     Right part -> case op of
                       8 | n == 1 -> pure (Left FrameProtocol)
                         | otherwise -> yield PeerClose
                       9 -> yield (PeerPing part)
                       10 -> yield (PeerPong part)
                       _ | final ->
                         pure (Right (JsonMessage (B.concat (reverse (part : parts))),
                                     Receiver (receive pull)))
                       _ -> go (Just op) (count + 1) (consumed + fromIntegral n) (part : parts)
      where yield msg = pure (Right (msg, Receiver (go kind count consumed parts)))
    lengthOf :: Word8 -> IO (Either FrameError Integer)
    lengthOf tiny
      | tiny < 126 = pure (Right (fromIntegral tiny))
      | otherwise = do
          bytes <- exact pull (if tiny == 126 then 2 else 8)
          pure $ do
            raw <- bytes
            let count = B.foldl' (\n c -> 256 * n + fromIntegral c) 0 raw
                minimal = if tiny == 126 then 126 else 65536
            if count < minimal || tiny == 127 && B.head raw `shiftR` 7 /= 0
              then Left FrameProtocol
              else Right count

exact :: Pull -> Int -> IO (Either FrameError B.ByteString)
exact pull = go []
  where
    go parts 0 = pure (Right (B.concat (reverse parts)))
    go parts left = do
      chunk <- pull left
      if B.null chunk then pure (Left EndOfPeer)
      else if B.length chunk > left then pure (Left FrameProtocol)
      else go (chunk : parts) (left - B.length chunk)

-- | Use the one-shot response engine, including header handling, cap and
-- retained final status, under the coordinator's tighter deadline.
fixtureRead :: ReadJob -> IORef (Maybe Int) -> IO B.ByteString -> IO Bool -> IO ReadResult
fixtureRead job status pull queued = fixtureExchange job status (\receiveResponse -> receiveResponse pull queued)

-- The synthetic adapter supplies connect and write work inside the same
-- one-shot deadline and status cell as parsing the final response.
fixtureExchange :: ReadJob -> IORef (Maybe Int)
                -> ((IO B.ByteString -> IO Bool -> IO (Outcome Order)) -> IO (Outcome Order))
                -> IO ReadResult
fixtureExchange job status exchange =
  let limits = production {micros = min (micros production) (readTimeout job)}
  in deadlineWithStatus limits status (exchange (response limits status (readRequest job)))
