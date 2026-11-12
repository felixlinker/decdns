module CLI (main) where

import Arguments
import DNS.Name (Name)
import DNS.ZoneFile (allRecords, Zone, AZone (zoneName))
import DNS.Wellformedness ( Issue, isFatal, zoneWellformed )
import NameConstraint (toStandardRecord, ConstrainedLabel)
import Parsing
import Resolvable.Consequences (allResolvable, immediateConsequences, resolutionOrder, toRule)
import Resolvable.Prolog.Core
import Resolvable.Querying (resolve)
import Resolvable.Resolvability
import Resolvable.Update.Disunification (computeRegressions)
import Util.Fresh (runFresh)
import Util.Monad (failLeftS)
import Util

import Control.Monad (when, unless)
import System.IO (hPrint, hPutStrLn, stderr)
import Control.Monad.Trans.Except (runExceptT)
import Control.Monad.Trans.Class (lift)
import qualified Data.Set as S
import System.Environment (getArgs)
import qualified System.Timeout as Sys

main :: IO ()
main = do
  (_options, commandArgs) <- parseArguments =<< getArgs
  (cmd, args) <- popArg commandArgs
  case cmd of
    "pl-resolvable" -> do
      (rootZ, rules) <- loadConfig args
      print $ fact () (TFunctor "starting_zone" [nameTerm rootZ])
      putStr (showKnowledgeBase $ S.toList rules)
    "graph" -> do
      (_, rules) <- loadConfig args
      print $ runFresh $ resolutionOrder rules
    _ | cmd `elem` ["resolves", "resolvable"] -> do
      (rootZ, rules) <- loadConfig args
      let res = runFresh $ immediateConsequences rules
      let facts = if cmd == "resolvable" then allResolvable rootZ res else res
      putStrLn $ showKnowledgeBase $ map toRule $ S.toList facts
    "parse-only" -> do
      parsed <- parseZones args
      mapM_ printZone parsed
    "query" -> do
      [addrsPath, keysPath, t, qn] <- return args
      addrs <- parseAddrs addrsPath
      keys <- parseDS keysPath
      t' <- parseTypeM t
      qn' <- parseNameM qn
      let time = if timeout _options <= 0
          then fmap Just
          else Sys.timeout (timeout _options * (10 :: Int) Prelude.^ (6 :: Int))
      (as, _, _) <- maybe (fail "timeout") return =<< time (resolve keys addrs t' qn')
      when (null as) (putStrLn "no response")
      mapM_ (print . fact ()) as
    _ | cmd `elem` ["regressions", "gains"] -> do
        (old, new) <- sepBy "::" args
        (oldRootZ, oldRules) <- loadConfig old
        (newRootZ, newRules) <- loadConfig new
        changes <- failLeftS $ runFresh $ runExceptT $ do
          oldFacts <- lift $ allResolvable oldRootZ <$> immediateConsequences oldRules
          newFacts <- lift $ allResolvable newRootZ <$> immediateConsequences newRules
          let regressions = computeRegressions oldFacts newFacts
          let gains = computeRegressions newFacts oldFacts
          if cmd == "regressions" then regressions else gains
        mapM_ print $ S.map toRule changes
      | otherwise -> fail "unknown command"
  where
    loadConfig :: [String] -> IO (Name String, S.Set (Rule RComp))
    loadConfig arguments = do
      (rootZ, zones) <- popArg arguments
      rootZoneName <- parseNameM rootZ
      zs <- parseZones zones
      cfg <- failLeftS $ runFresh $ runExceptT $ compileConfig rootZoneName zs
      return (rootZoneName, cfg)

    printZone :: Zone ConstrainedLabel -> IO ()
    printZone z = do
      putStrLn $ unwords ["% Zone", show $ zoneName z]
      mapM_ (print . toStandardRecord) $ allRecords z

    parseZones :: [FilePath] -> IO [Zone ConstrainedLabel]
    parseZones paths = do
      parsed <- parseZoneFiles zoneWellformed paths
      mapM_ printIssues (zip paths (map snd parsed))
      when (any (any isFatal . snd) parsed)
        (fail "fatal error encountered")
      return (map fst parsed)

    printIssues :: (FilePath, [Issue String]) -> IO ()
    printIssues (path, issues) = do
      unless (null issues) (hPutStrLn stderr $ unwords ["parsing", path])
      mapM_ (hPrint stderr) issues

    popArg :: [String] -> IO (String, [String])
    popArg [] = fail "too few arguments"
    popArg (cmd:args) = return (cmd, args)
