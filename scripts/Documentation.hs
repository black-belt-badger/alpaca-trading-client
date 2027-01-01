{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString.Lazy as Lazy
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as UTF8
import qualified Data.Text.IO as IO
import GHC.IO.Encoding (setLocaleEncoding)
import System.Directory (doesFileExist, removeFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>), takeDirectory)
import System.IO (utf8)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)
import qualified Text.XML as XML

main :: IO ()
main = do
  setLocaleEncoding utf8
  args <- getArgs
  case args of
    ["--coverage-policy"] -> Lazy.putStr (encode coveragePolicy <> "\n")
    [checker, bundle, stack] -> do
      checkGuide
      checkDocs stack (takeDirectory stack </> "alpaca-trading-api-0.1.0.0")
      checkDocs bundle "../alpaca-trading-api/dist/doc/html/alpaca-trading-api"
      let paths = bundle </> "src/Paths_alpaca_trading_client.html"
      exists <- doesFileExist paths
      when exists (removeFile paths)
      raw <- readDocument (bundle </> page)
      IO.writeFile (bundle </> page) (repair raw)
      checkLinks checker bundle
      putStrLn "PASS HTML exports, Hoogle, API references and local documentation links"
    _ -> die "Usage: Documentation.hs --coverage-policy | HADDOCK_BUNDLES CABAL_BUNDLE STACK_DOCS"

publicModule :: Text
publicModule = "Alpaca.Trading.Paper"

coveragePolicy :: Value
coveragePolicy = object
  [ "pairedPrefix" .= ("alpaca-trading-" :: Text)
  , "packages" .= [object
      [ "name" .= ("alpaca-trading-client" :: Text)
      , "publicModules" .= [publicModule]
      , "pathsPage" .= ("" :: Text)
      , "privateLink" .= object
          [ "file" .= ("" :: Text), "page" .= ("" :: Text)
          , "requiredLink" .= ("" :: Text), "oldTarget" .= ("" :: Text)
          ]
      , "crossLinks" .= ([] :: [Value])
      ]]
  , "requiredAssets" .= ([] :: [Text])
  , "baseMethods" .= object []
  ]

readDocument :: FilePath -> IO Text
readDocument path = T.replace "\r" "\n" . T.replace "\r\n" "\n" <$> IO.readFile path

page :: FilePath
page = T.unpack (T.replace "." "-" publicModule) ++ ".html"

require :: Bool -> String -> IO ()
require ok message = unless ok (die message)

checkGuide :: IO ()
checkGuide = do
  guide <- T.lines <$> readDocument "GUIDE.md"
  caller <- readDocument "examples/offline-consumer/app/Main.hs"
  case break (== "```haskell") guide of
    (_, _ : rest) | (code, _ : trailing) <- break (== "```") rest
                  , "```haskell" `notElem` trailing ->
        require (T.unlines code `T.isInfixOf` caller) "guide example differs from installed caller"
    _ -> die "Expected one complete Haskell example in GUIDE.md"

attributes :: FilePath -> IO [Map.Map XML.Name Text]
attributes path = do
  raw <- readDocument path
  let bytes = Lazy.fromStrict (UTF8.encodeUtf8 (T.replace "&nbsp;" " " raw))
  doc <- either (die . ((path ++ ": ") ++) . show) pure (XML.parseLBS XML.def bytes)
  let walk element = XML.elementAttributes element :
        concat [walk child | XML.NodeElement child <- XML.elementNodes element]
  pure (walk (XML.documentRoot doc))

checkDocs :: FilePath -> FilePath -> IO ()
checkDocs root apiRoot = do
  let types = T.words "PaperCredentials PaperError CredentialError"
      values = T.words "paperCredentials readPaper InvalidCredentials RejectedRequest SetupFailed TransportFailed TimedOut InvalidResponse UnsupportedEncoding BodyTooLarge"
      expected = Set.fromList (map ("t:" <>) types ++ map ("v:" <>) values)
      api = "Alpaca-Trading-Read.html"
  attrs <- attributes (root </> page)
  let ids = Set.fromList [i | a <- attrs, Just i <- [Map.lookup "id" a],
                             any (`T.isPrefixOf` i) ["t:", "v:"]]
  require (ids == expected) ("unexpected public surface in " ++ root)
  declarations <- T.lines <$> readDocument (root </> "alpaca-trading-client.txt")
  forM_ (types ++ values) $ \name ->
    require (any (\line -> line == "data " <> name || (name <> " :: ") `T.isPrefixOf` line) declarations)
      ("missing Hoogle export " ++ T.unpack name)
  targets <- attributes (apiRoot </> api)
  forM_ ["TradingRead", "Outcome"] $ \name -> do
    let fragment = "t:" <> name
        link = T.pack api <> "#" <> fragment
    require (any (maybe False (T.isSuffixOf link) . Map.lookup "href") attrs &&
             any ((== Just fragment) . Map.lookup "id") targets) ("missing API link " ++ T.unpack name)
  forM_ ["linuwial.css", "quick-jump.css", "haddock-bundle.min.js", "doc-index.html"] $ \asset -> do
    exists <- doesFileExist (root </> asset)
    require (exists && any (elem (T.pack asset) . Map.elems) attrs) ("missing asset " ++ asset)

-- Keep all original markup except Haddock's known dangling references.
repair :: Text -> Text
repair source = foldr fixMethod (foldr fixModule source ["Engine", "Response"]) methods
  where
    fixModule name = T.replace ("href=\"Alpaca-Trading-Paper-" <> name <> ".html\"")
                       ("href=\"src/Alpaca.Trading.Paper." <> name <> ".html\"")
    methods = T.words "show showsPrec showList -61--61- -47--61- toException fromException displayException backtraceDesired"
    fixMethod name html
      | ("id=\"v:" <> name <> "\"") `T.isInfixOf` html = html
      | otherwise =
          let prefix = "<a href=\"#v:" <> name <> "\""
              strip part = case T.breakOn "<" part of
                (label, end) | Just rest <- T.stripPrefix "</a>" end, not (T.null label) -> label <> rest
                _ -> prefix <> ">" <> part
          in case T.splitOn (prefix <> ">") (T.replace (prefix <> " class=\"selflink\">#</a>") "" html) of
               first : parts -> first <> T.concat (map strip parts)
               [] -> html

-- Project the two HTML pages' local references onto Markdown so the shared
-- checker resolves files and fragments in a disposable copy of the bundle.
checkLinks :: FilePath -> FilePath -> IO ()
checkLinks checker bundle = withSystemTempDirectory "client-doc-links" $ \stage -> do
  callProcess "cp" ["-R", bundle </> ".", stage]
  forM_ [page, "doc-index.html"] $ \file -> do
    attrs <- attributes (bundle </> file)
    let links = [if "#" `T.isPrefixOf` ref then T.pack file <> ref else ref
                | a <- attrs, key <- ["href", "src"], Just ref <- [Map.lookup key a],
                  not (any (`T.isPrefixOf` ref) ["/", "http:", "https:"])]
        escape = T.replace "<" "&lt;" . T.replace "\"" "&quot;" . T.replace "&" "&amp;"
    -- The shared Markdown checker also accepts links to directories. Haddock
    -- href/src references in this bundle must resolve to regular files.
    forM_ links $ \url -> do
      exists <- doesFileExist (bundle </> T.unpack (T.takeWhile (/= '#') url))
      require exists ("missing local documentation target " ++ T.unpack url)
    IO.writeFile (stage </> file ++ ".md")
      (T.unlines ["<a href=\"" <> escape url <> "\">reference</a>" | url <- links])
  callProcess checker ["check-markdown", stage]
