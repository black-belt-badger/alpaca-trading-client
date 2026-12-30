module Alpaca.Trading.Paper.Offline.Orders
  ( Tracked(..), Freshness(..), Observation(..), Signature(..), Difference(..)
  , emptyOrder, dirty, applyTrade, confirm, eligible
  ) where

import Alpaca.Trading.Decimal (Decimal)
import Alpaca.Trading.Orders (Order)
import Alpaca.Trading.Read (Token(..), TradingRead)
import Alpaca.Trading.TradeUpdates
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import Data.Time (UTCTime)

data Freshness = Uncertain | StreamObserved | RestConfirmed deriving (Eq, Show)

data Signature = Signature FillKind UTCTime Decimal Decimal deriving Eq

data Observation = Observation Text Text Signature deriving Eq

data Difference = RestCorrection deriving (Eq, Show)

data Tracked = Tracked
  { key :: !Text
  , request :: TradingRead Order
  , view :: Maybe Snapshot
  , rest :: Maybe Snapshot
  , freshness :: !Freshness
  , generation :: !Int
  , attempts :: !Int
  , blocked :: !Bool
  , executions :: !(Seq (Text, Signature))
  }

emptyOrder :: Text -> TradingRead Order -> Tracked
emptyOrder uid readOrder = Tracked uid readOrder Nothing Nothing Uncertain 0 0 False Seq.empty

dirty :: Tracked -> Tracked
dirty order = order { freshness = Uncertain, generation = generation order + 1 }

eligible :: Tracked -> Bool
eligible order = freshness order == Uncertain && attempts order < 3 && not (blocked order)

applyTrade :: Maybe Update -> Tracked -> (Tracked, Maybe Observation)
applyTrade (Just (Update (Known _) order fill)) old =
  let (observed, event) = record fill old
      updated = maybe (dirty observed) (advance observed) (snapshot (key old) order)
  in (updated, event)
applyTrade _ old = (dirty old, Nothing)

record :: Execution -> Tracked -> (Tracked, Maybe Observation)
record NonExecution old = (old, Nothing)
record (Execution (Fill kind time qty price (Just identifier))) old =
  let signature = Signature kind time qty price
      cache = executions old
  in case lookup identifier (toList cache) of
    Just prior
      | sameSignature signature prior -> (old, Nothing)
      | otherwise -> (dirty old, Nothing)
    Nothing ->
      let next = Seq.drop (max 0 (Seq.length cache - 127)) cache |> (identifier, signature)
      in (old { executions = next }, Just (Observation (key old) identifier signature))
  where
    toList = foldr (:) []
record _ old = (dirty old, Nothing)

sameSignature :: Signature -> Signature -> Bool
sameSignature (Signature k t q p) (Signature k' t' q' p') =
  k == k' && t == t' && compareDecimal q q' == EQ && compareDecimal p p' == EQ

advance :: Tracked -> Snapshot -> Tracked
advance old incoming = case view old of
  Nothing -> newer
  Just current -> case compare (snapshotTime incoming) (snapshotTime current) of
    LT -> old
    EQ | equivalentSnapshot incoming current -> old
       | otherwise -> dirty old
    GT | compareDecimal (snapshotQuantity incoming) (snapshotQuantity current) == LT -> dirty old
       | otherwise -> newer
  where
    newer = old
      { view = Just incoming
      , freshness = if freshness old == Uncertain then Uncertain else StreamObserved
      , generation = generation old + 1
      }

confirm :: Snapshot -> Tracked -> (Tracked, Maybe Difference)
confirm incoming old = case view old of
  Just current | snapshotTime incoming < snapshotTime current -> (old, Nothing)
  _ -> (old {view = Just incoming, rest = Just incoming, freshness = RestConfirmed}, discrepancy)
  where
    discrepancy = case view old of
      Just current
        | compareDecimal (snapshotQuantity incoming) (snapshotQuantity current) == LT
          || (snapshotTime incoming == snapshotTime current && not (equivalentSnapshot incoming current)) ->
            Just RestCorrection
      _ -> Nothing
