module Main (main) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString as Bytes
import Data.Char (isSpace)
import Data.List (isPrefixOf, stripPrefix, tails)
import System.Directory (canonicalizePath, doesFileExist, listDirectory)
import System.Exit (die, exitFailure)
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
  ledger <- readDocument "FIXTURES.md"
  checkFileLinks
  let expected = [entry | Just entry <- map ledgerEntry (lines ledger)]
  let roots = ["offline", "stream", "submit", "test-submit", "test", "test-offline", "test-stream", "examples", "scripts",
               "README.md", "GUIDE.md", "CHANGELOG.md", "LICENSE"]
  members <- concat <$> traverse observe roots
  case compareInventory expected members of
    [] -> putStrLn ("PASS " ++ show (length expected) ++ " source hashes")
    problems -> Bytes.hPut stderr (renderReport problems) >> exitFailure

readDocument :: FilePath -> IO String
readDocument path = withFile path ReadMode $ \handle -> do
  hSetEncoding handle utf8
  hSetNewlineMode handle universalNewlineMode
  hGetContents' handle

-- These five authored files promise that every inline destination is a file
-- in the package, including destinations in the extensionless license.
checkFileLinks :: IO ()
checkFileLinks = do
  root <- canonicalizePath "."
  forM_ ["README.md", "GUIDE.md", "CHANGELOG.md", "FIXTURES.md", "LICENSE"] $ \page -> do
    source <- readDocument page
    let links = [target | ']':'(':rest <- tails source,
                          (target, ')':_) <- [break (== ')') rest], not (null target)]
    forM_ links $ \target -> do
      resolved <- canonicalizePath target
      exists <- doesFileExist resolved
      unless (exists && (root ++ "/") `isPrefixOf` resolved) $
        die (page ++ ": broken file link " ++ target)

ledgerEntry :: String -> Maybe Expected
ledgerEntry line = do
  let (hex, rest) = splitAt 64 line
  digest <- parseSHA256 hex
  path <- stripPrefix "  " rest
  -- The Markdown ledger uses lowercase GNU sha256sum rows.
  if null path || any isSpace path || show digest /= hex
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
