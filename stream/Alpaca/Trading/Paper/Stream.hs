-- | Opt-in, bounded observation of one paper order. Requires a threaded runtime.
-- Callbacks receive cumulative snapshots, never individual execution receipts.
module Alpaca.Trading.Paper.Stream
  ( watchPaperOrder, Decision(..), Result(..), Uncertainty(..) ) where

import Alpaca.Trading.Orders (order)
import Alpaca.Trading.Paper.Dispatch (host)
import Alpaca.Trading.Paper.Engine (PaperCredentials(..), deadline, executeChecked, withPaperTLS)
import Alpaca.Trading.Paper.Response (Limits(..), PaperError(TimedOut), production)
import Alpaca.Trading.Read (Outcome(..), Token(..))
import Alpaca.Trading.TradeUpdates
import Control.Concurrent (threadDelay)
import Control.Exception (catch, throwIO)
import Control.Monad (unless, when)
import Data.Aeson.Decoding.Text (textToTokens)
import Data.Aeson.Decoding.Tokens
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Bits ((.&.))
import qualified Data.ByteString as Bytes
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as L
import qualified Data.Char as Char
import Data.Either (isLeft)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text, toLower)
import Data.Text.Encoding (decodeUtf8, decodeUtf8')
import qualified Network.TLS as TLS
import qualified Network.WebSockets as WS
import Network.WebSockets.Stream (makeStream)

-- | Return 'Stop' to end the observation without reconnecting.
data Decision = Continue | Stop deriving (Eq, Show)

-- | A recovered snapshot cannot restore a missed execution history.
data Result = Stopped | UncertainOrder Uncertainty | RecoveredSnapshotOnly Snapshot
  deriving Eq

-- | No last-known value is promoted to a confirmed order on failure.
data Uncertainty = InvalidOrder | ConnectionFailed | SubscriptionFailed
                 | InvalidUpdate | RecoveryFailed
  deriving (Eq, Show)

-- | Connect to the fixed paper stream, authenticate and wait for an exact
-- subscription acknowledgement. Deliver advancing snapshots for this UUID.
-- After a lost receive, reconnect once and reconcile via one HTTPS GET.
-- Each connection has a 90 second ceiling including callbacks, with 30 seconds
-- per receive. Caller cancellation propagates. A callback failure ends the run.
watchPaperOrder :: PaperCredentials -> Text -> (Snapshot -> IO Decision) -> IO Result
watchPaperOrder credentials uid notify = case order uid Nothing of
  Left _ -> pure (UncertainOrder InvalidOrder)
  Right req -> do
    first <- connectPaper credentials (\pending -> observe pending Nothing)
    case first of
      Finished result -> pure result
      Lost tracked -> do
        threadDelay 250000
        again <- connectPaper credentials (\_ _ -> recover req tracked)
        case again of
          Finished result -> pure result
          Lost _ -> pure (UncertainOrder RecoveryFailed)
  where
    observe pending tracked ws = do
      -- The absolute deadline may interrupt a receive before its own idle
      -- timer fires. Preserve its last observation for that race only.
      writeIORef pending (Lost tracked)
      incoming <- deadline production (const (receive ws))
      writeIORef pending connectionFailure
      case incoming of
        Left _ -> pure (Lost tracked)
        Right (Right (TradeUpdate (Just ident) event))
          | ident /= toLower uid -> observe pending tracked ws
          | otherwise -> advance pending tracked ws event
        Right (Right OtherStream) -> observe pending tracked ws
        Right (Right (ListeningReply (Just ["trade_updates"]))) -> observe pending tracked ws
        _ -> pure (Finished (UncertainOrder InvalidUpdate))
    -- Execution metadata may be absent even when the cumulative order
    -- projection is complete. Compare snapshots independently of fill IDs.
    advance pending tracked ws (Just (Update (Known _) value _))
      | Just current <- snapshot uid value = case tracked of
          Just old | snapshotTime current < snapshotTime old -> observe pending tracked ws
                   | snapshotTime current == snapshotTime old && equivalentSnapshot current old ->
                       observe pending tracked ws
          _ | Just _ <- consistent tracked current -> do
                decision <- notify current
                case decision of
                  Stop -> pure (Finished Stopped)
                  Continue -> observe pending (Just current) ws
            | otherwise -> invalid
    advance _ _ _ _ = invalid
    invalid = pure (Finished (UncertainOrder InvalidUpdate))
    recover req tracked = do
      response <- executeChecked unambiguous production{maxBody = messageBytes} credentials req
      pure . Finished $ case response of
        Right (Success _ value)
          | Just current <- snapshot uid value
          , Just confirmed <- consistent tracked current -> RecoveredSnapshotOnly confirmed
        _ -> UncertainOrder RecoveryFailed
    consistent Nothing current = Just current
    consistent (Just old) current
      | snapshotTime current > snapshotTime old
      , compareDecimal (snapshotQuantity current) (snapshotQuantity old) /= LT = Just current
      | equivalentSnapshot current old && snapshotTime current == snapshotTime old = Just current
      | otherwise = Nothing

data Attempt = Lost (Maybe Snapshot) | Finished Result

receive :: WS.Connection -> IO (Either MessageError Message)
receive ws = (decodeMessage <$> WS.receiveData ws) `catch` protocolError
  where
    -- Framing/size errors are invalid input, not a dropped connection.
    protocolError (WS.ParseException _) = pure (Left MalformedEnvelope)
    protocolError (WS.UnicodeException _) = pure (Left InvalidUtf8)
    -- The frame demultiplexer reports invalid continuation sequences as
    -- CloseRequest 1002, not ParseException. Retry only ordinary closure
    -- and explicit transient server closures.
    protocolError err@(WS.CloseRequest code _)
      | code `elem` [1000, 1001, 1011, 1012, 1013, 1014] = throwIO err
      | otherwise = pure (Left MalformedEnvelope)
    protocolError WS.ConnectionClosed = throwIO WS.ConnectionClosed

connectionFailure :: Attempt
connectionFailure = Finished (UncertainOrder ConnectionFailed)

connectPaper :: PaperCredentials -> (IORef Attempt -> WS.Connection -> IO Attempt) -> IO Attempt
connectPaper (Credentials keyId secret) action = do
  pending <- newIORef connectionFailure
  result <- deadline production{micros = 90000000} $ \_ -> withPaperTLS $ \ctx -> do
    reply <- newIORef (pure ())
    readBlock <- serverReader ctx (readIORef reply >>= id)
    let limit = WS.SizeLimit (fromIntegral messageBytes)
        options = WS.defaultConnectionOptions
          { WS.connectionFramePayloadSizeLimit = limit, WS.connectionMessageDataSizeLimit = limit }
    stream <- makeStream readBlock (mapM_ (TLS.sendData ctx))
    WS.runClientWithStream stream (B.unpack host) "/stream" options [] $ \ws -> do
      writeIORef reply (WS.sendCloseCode ws 1014 B.empty)
      WS.sendTextData ws (encode (object ["action" .= ("auth" :: Text),
        "key" .= decodeUtf8 keyId, "secret" .= decodeUtf8 secret]))
      auth <- deadline production (const (receive ws))
      if auth /= Right (Right (AuthorizationReply (Just Authenticated))) then refused
      else do
        WS.sendTextData ws ("{\"action\":\"listen\",\"data\":{\"streams\":[\"trade_updates\"]}}" :: L.ByteString)
        ack <- deadline production (const (receive ws))
        if ack == Right (Right (ListeningReply (Just ["trade_updates"]))) then action pending ws else refused
  case result of
    Left (TimedOut _) -> readIORef pending
    Left _ -> pure connectionFailure
    Right attempt -> pure attempt
  where refused = pure (Finished (UncertainOrder SubscriptionFailed))

-- The WebSocket decoder accepts frames in either direction and drops
-- reserved bits before delivering application data. No extensions are
-- negotiated here. Check each server header before passing a complete
-- frame to the library for assembly and control-message handling.
serverReader :: TLS.Context -> IO () -> IO (IO (Maybe B.ByteString))
serverReader ctx replyGateway = do
  buffer <- newIORef B.empty
  upgraded <- newIORef False
  fragmentBytes <- newIORef Nothing
  let invalid = throwIO (WS.ParseException "invalid paper stream header")
      pull = do
        block <- TLS.recvData ctx
        when (B.null block) (throwIO WS.ConnectionClosed)
        pure block
      -- A TLS record can contain part of the HTTP upgrade or multiple frames.
      header parts total suffix = do
        chunk <- pull
        let (before,after) = B.breakSubstring "\r\n\r\n" (suffix <> chunk)
            used = B.length before + 4 - B.length suffix
        if B.null after then do
          when (total + B.length chunk > 16384) invalid
          let combined = suffix <> chunk
          header (chunk:parts) (total + B.length chunk) (B.drop (B.length combined - 3) combined)
        else do
          when (total + used > 16384) invalid
          let response = B.concat (reverse (B.take used chunk:parts))
          unless (validUpgrade response) invalid
          writeIORef buffer (B.drop 4 after)
          writeIORef upgraded True
          pure response
      takeBytes n = readIORef buffer >>= collect [] n
      collect parts n chunk
        | B.length chunk >= n = do
            let (prefix,rest) = B.splitAt n chunk
            writeIORef buffer rest
            pure (B.concat (reverse (prefix:parts)))
        | otherwise = pull >>= collect (chunk:parts) (n - B.length chunk)
      frame = do
        -- Check each known header constraint before waiting for more bytes.
        first <- takeBytes 1
        previous <- readIORef fragmentBytes
        let flags = Bytes.index first 0
            opcode = flags .&. 15
            final = flags .&. 0x80 /= 0
            control = opcode >= 8
            allowed = if control then final && opcode `elem` [8,9,10]
                      else case previous of
                        Nothing -> opcode == 1 || opcode == 2
                        Just _ -> opcode == 0
        unless (allowed && flags .&. 0x70 == 0) invalid
        second <- takeBytes 1
        let marker = Bytes.index second 0
            prefix = first <> second
        when (marker >= 128 || (control && marker > 125) || (opcode == 8 && marker == 1)) invalid
        extra <- takeBytes (case marker of 126 -> 2; 127 -> 8; _ -> 0)
        let size = if B.null extra then fromIntegral marker
                   else Bytes.foldl' (\acc b -> acc * 256 + fromIntegral b) (0 :: Integer) extra
        unless (size <= fromIntegral messageBytes &&
                (marker /= 126 || size >= 126) && (marker /= 127 || size >= 65536)) invalid
        unless control $ do
          let total = maybe 0 id previous + size
          when (total > fromIntegral messageBytes) invalid
          writeIORef fragmentBytes (if final then Nothing else Just total)
        payload <- takeBytes (fromInteger size)
        -- Check both fields before the library can echo a close control.
        when (opcode == 8 && size >= 2) $ do
          let code = fromIntegral (Bytes.index payload 0) * 256 +
                     fromIntegral (Bytes.index payload 1) :: Int
              standard = code >= 1000 && code <= 1014 && code `notElem` [1004,1005,1006]
              application = code >= 3000 && code < 5000
          unless (standard || application) invalid
          when (isLeft (decodeUtf8' (B.drop 2 payload))) invalid
          -- websockets-0.13 maps the registered Bad Gateway code to 1002.
          -- Preserve it for an exact close reply and bounded recovery.
          when (code == 1014) (replyGateway >> throwIO (WS.CloseRequest 1014 L.empty))
        pure (prefix <> extra <> payload)
  pure $ do
    ready <- readIORef upgraded
    Just <$> if ready then frame else header [] 0 B.empty

-- The library verifies the challenge and status. Also require an HTTP/1.1
-- upgrade to the unextended protocol before sending the authorization JSON.
validUpgrade :: B.ByteString -> Bool
validUpgrade raw = case B.split '\n' (B.dropEnd 4 raw) of
  first:rest -> "HTTP/1.1 101 " `B.isPrefixOf` first && all validLine (first:rest)
    && all validField fields
    && values "upgrade" == ["websocket"]
    && "upgrade" `elem` concatMap (map trim . B.split ',') (values "connection")
    && length (values "sec-websocket-accept") == 1
    && all (null . values) ["sec-websocket-extensions","sec-websocket-protocol",
                            "transfer-encoding","content-length"]
    where
      fields = map (B.break (== ':') . B.map Char.toLower . stripCR) rest
      validField (name,value) = not (B.null name || B.null value) &&
        B.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("!#$%&'*+-.^_`|~" :: String))) name
      values name = [trim (B.drop 1 v) | (k,v) <- fields, k == name]
  _ -> False
  where
    stripCR line = maybe line id (B.stripSuffix "\r" line)
    validLine line = B.all (\c -> c == '\t' || c >= ' ' && c /= '\DEL') (stripCR line)
    trim = B.dropWhileEnd space . B.dropWhile space
    space c = c == ' ' || c == '\t'

-- Check the original wire keys before the released read decoder builds
-- an object. Match the API stream decoder's nesting and duplicate policy
-- without changing the default readPaper operation.
unambiguous :: B.ByteString -> Bool
unambiguous bytes = case decodeUtf8' bytes of
  Left _ -> False
  Right input -> maybe False (T.all (\c -> c `elem` (" \t\n\r" :: String)))
    (uniqueKeys 0 (textToTokens input))

uniqueKeys :: Int -> Tokens k e -> Maybe k
uniqueKeys depth tokens = case tokens of
  TkLit _ next -> Just next
  TkText _ next -> Just next
  TkNumber _ next -> Just next
  TkArrayOpen xs | depth < 16 -> items xs
  TkRecordOpen xs | depth < 16 -> pairs Set.empty xs
  _ -> Nothing
  where
    items (TkArrayEnd next) = Just next
    items (TkItem item) = uniqueKeys (depth + 1) item >>= items
    items (TkArrayErr _) = Nothing
    pairs _ (TkRecordEnd next) = Just next
    pairs keys (TkPair name value)
      | Set.member name keys = Nothing
      | otherwise = uniqueKeys (depth + 1) value >>= pairs (Set.insert name keys)
    pairs _ (TkRecordErr _) = Nothing
