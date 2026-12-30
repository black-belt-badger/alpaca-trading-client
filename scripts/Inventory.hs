module Main (main) where

import qualified Data.ByteString as Bytes
import Data.List (stripPrefix)
import System.Directory (listDirectory)
import System.Exit (exitFailure)
import System.FilePath.Posix ((</>), takeFileName)
import System.IO
  ( IOMode(ReadMode), hGetContents', hSetEncoding, hSetNewlineMode
  , stderr, universalNewlineMode, utf8, withFile
  )
import System.Posix.Files (getSymbolicLinkStatus, isDirectory, isRegularFile)
import Verification.Archive.Inventory
  ( Expected(..), Member(..), compareInventory, parseSHA256, renderReport
  , sha256, validPath
  )

main :: IO ()
main = do
  ledger <- withFile "FIXTURES.md" ReadMode $ \handle -> do
    hSetEncoding handle utf8
    hSetNewlineMode handle universalNewlineMode
    hGetContents' handle
  let expected = [entry | Just entry <- map ledgerEntry (lines ledger)]
  let roots = ["offline", "test", "test-offline", "examples", "scripts",
               "README.md", "GUIDE.md", "CHANGELOG.md", "LICENSE"]
  members <- concat <$> traverse observe roots
  case compareInventory expected members of
    [] -> putStrLn ("PASS " ++ show (length expected) ++ " source hashes")
    problems -> Bytes.hPut stderr (renderReport problems) >> exitFailure

ledgerEntry :: String -> Maybe Expected
ledgerEntry line = do
  let (hex, rest) = splitAt 64 line
  digest <- parseSHA256 hex
  path <- stripPrefix "  " rest
  -- The Markdown ledger uses lowercase GNU sha256sum rows.
  if null path || show digest /= hex
    then Nothing
    else Just (Expected path digest Nothing)

observe :: FilePath -> IO [Member]
observe path
  | takeFileName path `elem` [".stack-work", "dist", "dist-newstyle"] = pure []
  | not (validPath path) = pure [Unsupported path]
  | otherwise = do
      status <- getSymbolicLinkStatus path
      if isDirectory status
        then do
          children <- listDirectory path
          concat <$> traverse (observe . (path </>)) children
        else if isRegularFile status
          then do
            bytes <- Bytes.readFile path
            pure [Regular path (sha256 bytes) False]
          else pure [Unsupported path]
