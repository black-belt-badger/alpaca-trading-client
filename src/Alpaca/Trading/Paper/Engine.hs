module Alpaca.Trading.Paper.Engine
  (PaperCredentials(..), withPaperTLS, CredentialError(..), paperCredentials, execute, executeChecked, deadline, deadlineWithStatus) where

import Alpaca.Trading.Paper.Dispatch (approved, host)
import Alpaca.Trading.Paper.Response
import Alpaca.Trading.Read (TradingRead, Outcome, method, target)
import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (withAsync, wait)
import Control.Exception
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import qualified Data.ByteString.Lazy as L
import Data.IORef
import Data.Text.Encoding (encodeUtf8)
import Data.X509.CertificateStore (readCertificateStore)
import qualified Network.Socket as S
import qualified Network.Socket.ByteString as Socket
import qualified Network.TLS as TLS
import System.Timeout (timeout)

-- | Explicit paper key ID and secret. Opaque, with no rendering instance.
data PaperCredentials = Credentials !ByteString !ByteString

-- | Neither the field nor its value is disclosed.
data CredentialError = InvalidCredentials -- ^ Missing, empty or unsafe input.
  deriving (Eq, Show)

-- | Supply the key ID first, then the secret. Both must be nonempty visible
-- ASCII bytes. This check cannot establish which account a key belongs to.
paperCredentials :: ByteString -> ByteString -> Either CredentialError PaperCredentials
paperCredentials key secret
  | valid key && valid secret = Right (Credentials key secret)
  | otherwise = Left InvalidCredentials
  where valid s = not (B.null s) && B.all (\c -> c >= '!' && c <= '~') s

-- Keep the timer and caller's cancellation outside any library exception
-- translation. Only synchronous worker failures are converted to diagnostics.
deadline :: Limits -> (IORef (Maybe Int) -> IO a) -> IO (Either PaperError a)
deadline lim action = do
  final <- newIORef Nothing
  deadlineWithStatus lim final (action final)

-- The offline coordinator owns this same status cell when it drives the deadline.
deadlineWithStatus :: Limits -> IORef (Maybe Int) -> IO a -> IO (Either PaperError a)
deadlineWithStatus lim final action = do
  let failed e
        | Just err <- fromException e = pure (Left err)
        | Just (SomeAsyncException _) <- fromException e = throwIO e
        | otherwise = Left . TransportFailed <$> readIORef final
  result <- timeout (micros lim) $
    withAsync ((Right <$> action) `catch` failed) wait
  maybe (Left . TimedOut <$> readIORef final) pure result

execute :: Limits -> PaperCredentials -> TradingRead a -> IO (Either PaperError (Outcome a))
execute = executeChecked (const True)

executeChecked :: (ByteString -> Bool) -> Limits -> PaperCredentials
               -> TradingRead a -> IO (Either PaperError (Outcome a))
executeChecked acceptBody lim credentials r = deadline lim $ \final -> do
  let prefix = encodeUtf8 (method r <> " " <> target r)
            <> " HTTP/1.1\r\nHost: " <> host
            <> "\r\nConnection: close\r\nAccept-Encoding: identity\r\n"
  unless (approved r prefix) (throwIO RejectedRequest)
  withPaperTLS $ \ctx -> do
    let Credentials key secret = credentials
        request = prefix <> "APCA-API-KEY-ID: " <> key
               <> "\r\nAPCA-API-SECRET-KEY: " <> secret <> "\r\n\r\n"
        pull = do
          bs <- TLS.recvData ctx
          when (B.null bs) $ do
            clean <- TLS.closeNotifyReceived ctx
            unless clean (readIORef final >>= throwIO . InvalidResponse)
          pure bs
        -- Process queued alerts and tickets until application data, EOF or
        -- an idle record boundary. The original deadline remains in force.
        queued = either (const False) (not . B.null) <$> TLS.recvDataWith ctx (pure ())
    TLS.sendData ctx (L.fromStrict request)
    checkedResponse acceptBody lim final r pull queued

-- Share the fixed origin, CA store, hostname verification and socket lifetime.
-- The caller owns the deadline, including resolution and handshake.
withPaperTLS :: (TLS.Context -> IO a) -> IO a
withPaperTLS use = do
  -- Read the distribution bundle explicitly. System store discovery can
  -- honor ambient path overrides. The TLS default logger reads SSLKEYLOGFILE.
  store <- setup (readCertificateStore "/etc/ssl/certs/ca-certificates.crt")
           >>= maybe (throwIO SetupFailed) pure
  let params = TLS.defaultParamsClient hostname ""
      config = params
        { TLS.clientShared = (TLS.clientShared params) { TLS.sharedCAStore = store }
        , TLS.clientDebug = (TLS.clientDebug params) { TLS.debugKeyLogger = const (pure ()) }
        }
  address <- resolve
  bracket (setup (S.openSocket address)) S.close $ \socket -> do
    S.connect socket (S.addrAddress address)
    phase <- newIORef RecordHeader
    ctx <- setup (TLS.contextNew (PaperSocket socket phase) config)
    TLS.handshake ctx
    use ctx
  where
    hostname = B.unpack host
    -- getaddrinfo may block in libc. Only the lookup can outlive cancellation.
    -- The resolver never sees credentials, opens HTTP sockets or sends a read.
    resolve = do
      box <- newEmptyMVar
      let hints = S.defaultHints { S.addrSocketType = S.Stream, S.addrFlags = [S.AI_NUMERICSERV] }
      void $ forkFinally (S.getAddrInfo (Just hints) (Just hostname) (Just "443")) (putMVar box)
      addresses <- takeMVar box >>= either throwIO pure
      case addresses of
        x:_ -> pure x
        [] -> throwIO (TransportFailed Nothing)

-- tls-2.6.5 uses the same give-up action throughout recvDataWith. Its
-- Record.Recv requests a five-byte header then the body, under the read
-- lock. Only the first byte of a header may give up. Complete both reads
-- with the normal socket backend so TCP fragmentation cannot abort them.
data RecordPhase = RecordHeader | RecordBody
data PaperSocket = PaperSocket S.Socket (IORef RecordPhase)

instance TLS.HasBackend PaperSocket where
  initializeBackend (PaperSocket socket _) = TLS.initializeBackend socket
  getBackend (PaperSocket socket _) = TLS.getBackend socket
  getBackendSendWith (PaperSocket socket _) = TLS.getBackendSendWith socket
  getBackendRecvWith (PaperSocket socket phase) = Just $ TLS.RecvWith $ \n giveUp -> do
    let receive = TLS.backendRecv (TLS.getBackend socket)
    part <- readIORef phase
    case part of
      RecordHeader -> do
        first <- Socket.recvWith socket 1 giveUp
        case first of
          Right byte | not (B.null byte) -> do
            rest <- receive (n - 1)
            writeIORef phase RecordBody
            pure (Right (byte <> rest))
          _ -> pure first
      RecordBody -> do
        body <- receive n
        writeIORef phase RecordHeader
        pure (Right body)

setup :: IO a -> IO a
setup work = work `catch` \e -> case fromException e of
  Just (SomeAsyncException _) -> throwIO e
  Nothing -> throwIO SetupFailed
