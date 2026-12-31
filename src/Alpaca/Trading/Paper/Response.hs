{-# LANGUAGE BangPatterns #-}
module Alpaca.Trading.Paper.Response (PaperError(..), Limits(..), production, response, checkedResponse, framedResponse) where

import Alpaca.Trading.Read (TradingRead, Outcome, decodeResponse)
import Control.Exception (Exception, evaluate, throwIO)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Char (digitToInt, isDigit, isHexDigit)
import Data.IORef

-- | Local failures. A status is retained once the final status line is valid.
-- HTTP classifications and malformed JSON at 200 use the API's 'Outcome'.
data PaperError
  = RejectedRequest -- ^ The unsigned dispatch did not match a permitted read.
  | SetupFailed -- ^ Local trust or transport initialization failed.
  | TransportFailed (Maybe Int) -- ^ Resolution, connection, TLS or I/O failed.
  | TimedOut (Maybe Int) -- ^ The single overall deadline expired.
  | InvalidResponse (Maybe Int) -- ^ Invalid HTTP syntax, framing or header limits.
  | UnsupportedEncoding Int -- ^ A successful entity was not identity encoded.
  | BodyTooLarge Int -- ^ A successful body exceeded the local byte cap.
  deriving (Eq, Show)

instance Exception PaperError

data Limits = Limits { micros, maxBody, maxHeaders, maxLine, maxFields :: Int }

production :: Limits
production = Limits 30000000 (32*1024*1024) 65536 8192 100

type Headers = [(ByteString, ByteString)]

-- A pull returns at most one TLS record. Empty means authenticated TLS EOF.
-- Keep unconsumed bytes once, including across informational responses.
response :: Limits -> IORef (Maybe Int) -> TradingRead a -> IO ByteString -> IO Bool -> IO (Outcome a)
response = checkedResponse (const True)

checkedResponse :: (ByteString -> Bool) -> Limits -> IORef (Maybe Int) -> TradingRead a
                -> IO ByteString -> IO Bool -> IO (Outcome a)
checkedResponse acceptBody lim final r pull queued = do
  (code,hs,body) <- framedResponse (== 200) lim final pull queued
  when (code == 200 && not (acceptBody body)) (throwIO (InvalidResponse (Just code)))
  evaluate (decodeResponse r code hs body)

-- Internal only. Reads still skip error bodies. A submission also needs
-- the original, bounded denial envelope before classifying a rejection.
framedResponse :: (Int -> Bool) -> Limits -> IORef (Maybe Int)
               -> IO ByteString -> IO Bool -> IO (Int, Headers, ByteString)
framedResponse wantBody lim final pull queued = do
  buffer <- newIORef B.empty
  budget <- newIORef (maxHeaders lim, maxFields lim)
  let invalid :: IO b
      invalid = readIORef final >>= throwIO . InvalidResponse
      takeBlock = do
        bs <- readIORef buffer
        if B.null bs then pull else writeIORef buffer B.empty >> pure bs
      -- Fragmented lines cost linear time. Enforce CRLF, including on chunks.
      line = collect [] 0
      collect acc !n = do
        bs <- takeBlock
        let (part, rest) = B.break (== '\n') bs
            total = n + B.length part
        when (B.null bs || total > maxLine lim + 1) invalid
        if B.null rest then collect (part:acc) total else do
          writeIORef buffer (B.tail rest)
          case B.unsnoc (B.concat (reverse (part:acc))) of
            Just (content, '\r') -> pure content
            _ -> invalid
      headerLine = do
        bs <- line
        (bytes,fields) <- readIORef budget
        let left = bytes - B.length bs - 2
        let used = if B.null bs then 0 else 1
        when (left < 0 || fields < used) invalid
        writeIORef budget $! (left, fields - used)
        pure bs
      headers = do
        bs <- headerLine
        if B.null bs then pure [] else do
          let (name,rest) = B.break (== ':') bs
          unless (not (B.null name) && B.all token name && not (B.null rest)
                  && B.all fieldByte rest) invalid
          ((lower name, trim (B.tail rest)) :) <$> headers
      start = do
        first <- headerLine
        let (version,suffix) = B.splitAt 9 first
            (digits,reason) = B.splitAt 3 suffix
        unless (version `elem` ["HTTP/1.1 ", "HTTP/1.0 "]
                && B.length digits == 3 && B.all isDigit digits
                && " " `B.isPrefixOf` reason && B.all fieldByte reason) invalid
        let code = B.foldl' (\n c -> 10*n + digitToInt c) 0 digits
        when (code < 100) invalid
        when (code >= 200 || code == 101) (writeIORef final (Just code))
        hs <- headers
        let te = values "transfer-encoding" hs
            cl = values "content-length" hs
        if code < 200 && code /= 101 then do
          unless (null te && null cl) invalid
          start
        else if not (wantBody code) then pure (code,hs,B.empty)
        else if code == 204 then do
          -- A 204 ends at the header boundary, even on a persistent socket.
          unless (null te && null cl) invalid
          body <- endFrame emptyBody
          pure (code,hs,body)
        else do
          unless (map lower (values "content-encoding" hs) `elem` [[], ["identity"]])
            (throwIO (UnsupportedEncoding code))
          body <- case (map lower te,cl) of
            ([],[]) -> toEOF emptyBody
            ([],[raw]) -> do
              count <- size 10 isDigit raw
              exact count emptyBody >>= endFrame
            (["chunked"],[]) | version == "HTTP/1.1 " -> chunks emptyBody >>= endFrame
            _ -> invalid
          pure (code,hs,body)
      -- No pipelining. Check both the current record and queued application
      -- data. The close-delimited path has already consumed authenticated EOF.
      endFrame body = do
        rest <- readIORef buffer
        unless (B.null rest) invalid
        extra <- queued
        when extra invalid
        pure (finish body)
      -- Saturate before arithmetic can overflow even on a maximal line.
      size base good raw = do
        unless (not (B.null raw) && B.all good raw) invalid
        let add n c = min (maxBody lim + 1) (base*n + digitToInt c)
        pure (B.foldl' add 0 raw)
      check n body = when (n > maxBody lim - consumed body) (readIORef final >>= maybe invalid (throwIO . BodyTooLarge))
      exact 0 body = pure body
      exact n body = do
        check n body
        bs <- takeBlock
        when (B.null bs) invalid
        let (part,rest) = B.splitAt n bs
        writeIORef buffer rest
        exact (n - B.length part) $! append body part
      toEOF body = do
        bs <- takeBlock
        if B.null bs then pure (finish body) else do
          check (B.length bs) body
          toEOF $! append body bs
      chunks body = do
        n <- line >>= size 16 isHexDigit
        if n == 0 then do
          trailers <- headers
          when (any ((`elem` ["content-length","transfer-encoding","content-encoding"]) . fst) trailers) invalid
          pure body
        else do
          more <- exact n body
          end <- line
          unless (B.null end) invalid
          chunks more
  start

-- Coalesce small records so a trickle cannot retain a list node or a
-- sliced backing buffer per byte for the lifetime of the response.
data Body = Body !Int !Int ![ByteString] ![ByteString]

consumed :: Body -> Int
consumed (Body n _ _ _) = n

emptyBody :: Body
emptyBody = Body 0 0 [] []

append :: Body -> ByteString -> Body
append (Body n pending parts blocks) bs
  | buffered < 16384 = Body total buffered pieces blocks
  | otherwise = let !block = B.concat (reverse pieces) in Body total 0 [] (block : blocks)
  where
    pieces = bs : parts
    buffered = pending + B.length bs
    total = n + B.length bs

finish :: Body -> ByteString
finish (Body _ _ parts blocks) = B.concat (reverse blocks ++ reverse parts)

values :: ByteString -> Headers -> [ByteString]
values key hs = [v | (k,v) <- hs, k == key]

token, fieldByte :: Char -> Bool
token c = isDigit c || ('A' <= c && c <= 'Z') || ('a' <= c && c <= 'z')
       || c `elem` ("!#$%&'*+-.^_`|~" :: String)
fieldByte c = c == '\t' || (c >= ' ' && c /= '\DEL')

lower, trim :: ByteString -> ByteString
lower = B.map (\c -> if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c)
trim = B.dropWhile space . B.dropWhileEnd space
  where space c = c == ' ' || c == '\t'
