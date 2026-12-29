-- Only an exact, independently reconstructed API read can reach signing.
module Alpaca.Trading.Paper.Dispatch (host, approved, canonical) where

import qualified Alpaca.Trading.Assets as A
import qualified Alpaca.Trading.Orders as O
import qualified Alpaca.Trading.Read as R
import Control.Monad (guard)
import qualified Data.ByteString as B
import Data.Char (digitToInt, isAscii, isAlphaNum, isHexDigit)
import Data.List (isSubsequenceOf)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Text.Read (readMaybe)

host :: B.ByteString
host = "paper-api.alpaca.markets"

-- Check the complete unsigned prefix, including the absence of additional
-- headers and body. There is no URL parser or request rewriting after this.
approved :: R.TradingRead a -> B.ByteString -> Bool
approved r prefix =
  R.method r == "GET" && canonical (R.path r) (R.query r)
  && prefix == "GET " <> encodeUtf8 (R.path r <> suffix) <> " HTTP/1.1\r\n"
            <> "Host: paper-api.alpaca.markets\r\nConnection: close\r\nAccept-Encoding: identity\r\n"
  where
    suffix = case R.query r of
      [] -> ""
      pairs -> "?" <> T.intercalate "&" [k <> "=" <> v | (k,v) <- pairs]

-- Decode individual components for validation only. Delimiters must have
-- been consumed by the route grammar, never as part of a raw component.
unescape :: Text -> Maybe Text
unescape value = do
  bytes <- go [] (T.unpack value)
  either (const Nothing) Just (decodeUtf8' (B.pack bytes))
  where
    unreserved c = isAscii c && (isAlphaNum c || c `elem` ("._~-" :: String))
    upperHex c = isHexDigit c && c <= 'F'
    go acc [] = Just (reverse acc)
    go acc ('%':a:b:xs) | upperHex a && upperHex b = do
      let n = 16 * digitToInt a + digitToInt b
      guard (not (unreserved (toEnum n)))
      go (fromIntegral n : acc) xs
    go acc (c:xs) | unreserved c = go (fromIntegral (fromEnum c) : acc) xs
    go _ _ = Nothing

canonical :: Text -> [(Text, Text)] -> Bool
canonical p qs = maybe False id $ case T.splitOn "/" p of
  ["","v2","account"] -> pure (null qs)
  ["","v2","clock"] -> pure (null qs)
  ["","v2","positions"] -> pure (null qs)
  ["","v2","assets",s] -> segment s
  ["","v2","positions",s] -> segment s
  ["","v2","assets"] -> do
    keys ["status","asset_class","exchange","attributes"]
    f <- A.AssetFilters <$> one "status" <*> one "asset_class"
                        <*> csv "exchange" <*> csv "attributes"
    pure (matches (A.assets f))
  ["","v2","orders"] -> do
    keys ["status","limit","after","until","direction","nested","symbols","side",
          "asset_class","before_order_id","after_order_id"]
    f <- O.OrderFilters <$> one "status" <*> traverse readMaybeText (lookup "limit" qs)
                        <*> one "after" <*> one "until" <*> one "direction"
                        <*> nested <*> csv "symbols" <*> one "side" <*> csv "asset_class"
                        <*> one "before_order_id" <*> one "after_order_id"
    pure (matches (O.orders f))
  ["","v2","orders",uid] -> do
    keys ["nested"]
    let groups = T.splitOn "-" uid
    guard (map T.length groups == [8,4,4,4,12] && all (T.all isHexDigit) groups)
    matches . O.order uid <$> nested
  ["","v2","orders:by_client_order_id"] -> do
    keys ["client_order_id"]
    matches . O.orderByClientId <$> (lookup "client_order_id" qs >>= unescape)
  _ -> Nothing
  where
    keys allowed = guard (map fst qs `isSubsequenceOf` allowed)
    matches x = either (const False) (\r -> R.path r == p && R.query r == qs) x
    one k = traverse unescape (lookup k qs)
    csv k = maybe (Just []) (traverse unescape . T.splitOn ",") (lookup k qs)
    readMaybeText t = guard (T.length t <= 3) >> readMaybe (T.unpack t)
    nested = traverse (\v -> lookup v [("true",True),("false",False)]) (lookup "nested" qs)
    segment s = do
      let parts = T.splitOn "%2F" s
          valid t = t `notElem` ["",".",".."] && T.all allowed t
          allowed c = ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
                   || ('0' <= c && c <= '9') || c `elem` ("._-" :: String)
      pure (null qs && length parts <= 2 && all valid parts)
