{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (myThreadId, throwTo)
import Control.Concurrent.Async (concurrently)
import Control.Exception (AsyncException(UserInterrupt), bracket, finally)
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import System.Environment (getArgs)
import System.Exit (ExitCode(ExitSuccess))
import System.IO (hClose, hIsEOF, stderr)
import System.Posix.Signals (Handler(CatchOnce), installHandler, sigINT, sigTERM)
import System.Process (CreateProcess(env), proc)
import Verification.Process.Interactive (Pipes, childError, childInput, childOutput, withChild)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [namespace, contracts, peer] -> withStopHandlers (supervise namespace contracts peer)
    _ -> fail "Usage: supervise-peer NAMESPACE CONTRACTS PEER"

-- A signal must interrupt the owner so both withChild scopes unwind.
withStopHandlers :: IO () -> IO ()
withStopHandlers action = do
  owner <- myThreadId
  let withHandler signal = bracket
        (installHandler signal (CatchOnce (throwTo owner UserInterrupt)) Nothing)
        (\previous -> installHandler signal previous Nothing)
  withHandler sigINT $ \_ -> withHandler sigTERM (const action)

supervise :: FilePath -> FilePath -> FilePath -> IO ()
supervise namespace contracts peer = do
  (peerStatus, (started, ())) <- withChild 240000000 (proc "/bin/sh" [namespace, "--peer", peer]) $ \observer ->
    concurrently (runContracts observer) (drainDiagnostics observer)
  requireSuccess "Python transport peer" peerStatus
  unless started (fail "Python transport peer exited before READY")
  where
    runContracts observer = do
      eof <- hIsEOF (childOutput observer)
      if eof then pure False else do
        readiness <- C.hGetLine (childOutput observer)
        unless (readiness == "READY") (fail ("Unexpected peer readiness: " ++ show readiness))
        (status, ((), ((), ()))) <- withChild 220000000 contractsSpec $ \engine ->
          concurrently (forwardCommands observer engine) $
            concurrently (forwardResults engine observer) (rejectDiagnostics engine)
        requireSuccess "Contracts engine" status
        unlessM (hIsEOF (childOutput observer)) (fail "Transport peer wrote commands after FINISH")
        pure True

    contractsSpec = (proc contracts ["peer"]) { env = Just environment }

    environment =
      [ (name, "http://127.0.0.1:8443")
      | name <- ["http_proxy", "HTTP_PROXY", "https_proxy", "HTTPS_PROXY", "all_proxy", "ALL_PROXY"]
      ] ++
      [ ("APCA_API_BASE_URL", "http://127.0.0.1:8080")
      , ("APCA_API_KEY_ID", "poison-id")
      , ("APCA_API_SECRET_KEY", "poison-secret")
      , ("SYSTEM_CERTIFICATE_PATH", "unknown")
      , ("SSL_CERT_FILE", "unknown")
      , ("SSLKEYLOGFILE", "no-key-log")
      , ("LANG", "C.UTF-8")
      ]

forwardCommands :: Pipes -> Pipes -> IO ()
forwardCommands observer engine = do
  command <- C.hGetLine (childOutput observer)
  case C.stripPrefix "SEND " command of
    Just payload -> C.hPutStrLn (childInput engine) payload >> forwardCommands observer engine
    Nothing
      | command == "FINISH" -> hClose (childInput engine)
      | otherwise -> fail ("Unexpected peer command: " ++ show command)

-- Byte for byte, including EOF and any unsolicited output. The Python oracle
-- still owns response validation and decides when to read each result.
forwardResults :: Pipes -> Pipes -> IO ()
forwardResults engine observer = copy `finally` hClose (childInput observer)
  where
    copy = do
      bytes <- B.hGetSome (childOutput engine) 4096
      unless (B.null bytes) (B.hPut (childInput observer) bytes >> copy)

drainDiagnostics :: Pipes -> IO ()
drainDiagnostics pipes = do
  bytes <- B.hGetSome (childError pipes) 4096
  unless (B.null bytes) (B.hPut stderr bytes >> drainDiagnostics pipes)

rejectDiagnostics :: Pipes -> IO ()
rejectDiagnostics pipes = do
  bytes <- B.hGetSome (childError pipes) 4096
  unless (B.null bytes) (fail ("Unexpected contracts diagnostics: " ++ show bytes))

unlessM :: IO Bool -> IO () -> IO ()
unlessM condition action = condition >>= flip unless action

requireSuccess :: String -> ExitCode -> IO ()
requireSuccess label status = unless (status == ExitSuccess) (fail (label ++ " exited with " ++ show status))
