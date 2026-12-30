{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM, forM_, unless, void)
import Data.Aeson (eitherDecodeStrict', withObject, (.:), (.:?))
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as Bytes
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Distribution.InstalledPackageInfo (installedUnitId, parseInstalledPackageInfo)
import Distribution.Types.UnitId (unUnitId)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (isAbsolute, (</>))
import System.Posix.Files (getSymbolicLinkStatus, isRegularFile)
import Verification.Cabal.Origin (Expected(FromCheckout), verifyOrigin)
import Verification.Cabal.Plan
  ( Origin(PreExisting), Plan, UnitId, packageName, compilerAbi, compilerId, componentName
  , components, decodePlan, depends, origin, select, storeUnit, unitId, units
  )

main :: IO ()
main = do
  args <- getArgs
  case args of
    [out] -> registerDependencies out
    _ -> die "Usage: InstallPlan.hs OUTPUT"

registerDependencies :: FilePath -> IO ()
registerDependencies out = do
  raw <- Bytes.readFile (out </> "plan.json")
  plan <- either fail pure (decodePlan raw)
  local <- localUnitIds raw
  let alpaca = filter (isPrefixOf "alpaca-" . packageName) (Map.elems (units plan))
  forM_ alpaca $ \unit -> do
    unless (Set.member (unitId unit) local) (fail ("Expected local style: " ++ unitId unit))
    void (verifyOrigin unit "0.1.0.0" (FromCheckout (out </> packageName unit)))
  (api, _) <- either fail pure (select plan "alpaca-trading-api" "lib")
  (_, client) <- either fail pure (select plan "alpaca-trading-client" "lib")
  unless (Set.member (unitId api) (depends client)) (fail "Client library must depend directly on local API")
  let direct = Set.unions [depends c | unit <- alpaca, c <- components unit, componentName c == "lib"]
  store <- readStore plan (out </> "paths.json")
  selected <- either fail pure (libraryDependencies plan local direct)
  -- Check all selected registrations before copying any into the new database.
  registrations <- forM (Set.toAscList selected) $ \ident -> do
    let name = ident ++ ".conf"
        path = store </> "package.db" </> name
    status <- getSymbolicLinkStatus path
    unless (isRegularFile status) (fail ("Expected regular registration: " ++ path))
    bytes <- Bytes.readFile path
    (_, info) <- either (fail . ((path ++ ": ") ++) . show) pure (parseInstalledPackageInfo bytes)
    unless (unUnitId (installedUnitId info) == ident) $
      fail ("Registration unit ID mismatch: " ++ path)
    pure (name, bytes)
  forM_ registrations $ \(name, bytes) -> Bytes.writeFile (out </> "db" </> name) bytes
  putStrLn ("Registered " ++ show (length registrations) ++ " selected library dependencies")

-- cabal-origin represents both local and inplace directory sources as Checkout.
-- Preserve the installer's local-style check for every Alpaca component.
localUnitIds :: Bytes.ByteString -> IO (Set.Set UnitId)
localUnitIds raw = do
  rows <- either fail pure (eitherDecodeStrict' raw >>= parseEither styles)
  pure (Set.fromList [ident | (ident, Just style) <- rows, style == ("local" :: String)])
  where
    styles = withObject "plan" $ \plan ->
      plan .: "install-plan" >>= mapM (withObject "unit" $ \row ->
        (,) <$> row .: "id" <*> row .:? "style")

readStore :: Plan -> FilePath -> IO FilePath
readStore plan path = do
  raw <- Bytes.readFile path
  (compiler, abiTag, store) <- either fail pure (eitherDecodeStrict' raw >>= parseEither compilerPaths)
  unless (compiler == compilerId plan && abiTag == compilerId plan ++ "-" ++ compilerAbi plan) $
    fail "Cabal store compiler or ABI does not match the archive plan"
  unless (isAbsolute store) (fail "Expected an absolute Cabal store path")
  pure store
  where
    compilerPaths = withObject "Cabal paths" $ \paths ->
      paths .: "compiler" >>= withObject "compiler paths" (\compiler ->
        (,,) <$> compiler .: "id" <*> compiler .: "abi-tag" <*> compiler .: "store-path")

-- Cabal Simple uses the global package database for pre-existing units. Only
-- follow library edges of the selected library, without build tools or tests.
libraryDependencies :: Plan -> Set.Set UnitId -> Set.Set UnitId -> Either String (Set.Set UnitId)
libraryDependencies plan local direct = walk Set.empty (Set.toList direct)
  where
    walk seen [] = Right seen
    walk seen (key : rest)
      | Set.member key seen || Set.member key local = walk seen rest
      | otherwise = case Map.lookup key (units plan) of
          Nothing -> Left ("Missing library dependency: " ++ key)
          Just unit
            | origin unit == PreExisting -> walk seen rest
            | not (storeUnit unit) -> Left ("Expected a store library dependency: " ++ key)
            | otherwise -> walk (Set.insert key seen) (children unit ++ rest)
    children unit = [key | component <- components unit, isLibrary (componentName component),
                          key <- Set.toList (depends component)]
    isLibrary name = name == "lib" || "lib:" `isPrefixOf` name
