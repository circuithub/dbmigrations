{-# LANGUAGE OverloadedStrings #-}
-- |This test guards against exponential blowup in dependency
-- resolution when the migration graph is a non-linear DAG.  It
-- simulates what the @upgrade@ command does -- for each missing
-- migration, compute 'migrationsToApply' and apply the results -- over
-- a "diamond ladder" graph: each level has two migrations and both
-- migrations of level N depend on both migrations of level N-1.  Such
-- a graph has 2*depth+2 migrations but exponentially many
-- root-to-leaf paths, which historically made 'dependencies'
-- enumerate every path.
module NonLinearStressTest
    ( tests
    )
where

import Test.HUnit
import Control.Monad ( forM_ )
import Data.IORef
import qualified Data.Map as Map
import Data.Maybe ( fromMaybe )
import qualified Data.Text as T
import Data.Text ( Text )
import Data.Time.Clock ( UTCTime, getCurrentTime, diffUTCTime )
import System.Environment ( lookupEnv )

import Database.Schema.Migrations ( migrationsToApply, missingMigrations )
import Database.Schema.Migrations.Backend
import Database.Schema.Migrations.Migration
import Database.Schema.Migrations.Store hiding ( getMigrations )

-- Depth of the ladder.  2*depth+2 migrations in total.  Overridable
-- with the STRESS_DEPTH environment variable for experimentation.
defaultDepth :: Int
defaultDepth = 22

-- The whole simulated upgrade must finish within this many seconds.
timeLimitSeconds :: Double
timeLimitSeconds = 10

ts :: UTCTime
ts = read "2009-04-15 10:02:06 UTC"

blankMigration :: Migration
blankMigration = Migration { mTimestamp = Just ts
                           , mId = undefined
                           , mDesc = Nothing
                           , mApply = ""
                           , mRevert = Nothing
                           , mDeps = []
                           }

levelName :: String -> Int -> Text
levelName side i = T.pack (side ++ show i)

-- |A "diamond ladder": base <- {a1,b1} <- {a2,b2} <- ... <- top,
-- where each level depends on *both* migrations of the previous
-- level.
diamondLadder :: Int -> [Migration]
diamondLadder depth = base : concatMap level [1..depth] ++ [top]
    where
      base = blankMigration { mId = "base" }
      top = blankMigration { mId = "top"
                           , mDeps = previousLevel (depth + 1)
                           }
      level i = [ blankMigration { mId = levelName "a" i
                                 , mDeps = previousLevel i
                                 }
                , blankMigration { mId = levelName "b" i
                                 , mDeps = previousLevel i
                                 }
                ]
      previousLevel 1 = ["base"]
      previousLevel i = [levelName "a" (i - 1), levelName "b" (i - 1)]

-- |A backend that records applied migrations in an IORef, in
-- application order.
recordingBackend :: IORef [Text] -> Backend
recordingBackend ref =
    Backend { getBootstrapMigration = undefined
            , isBootstrapped = return True
            , applyMigration = \m -> modifyIORef' ref (mId m:)
            , revertMigration = const undefined
            , getMigrations = readIORef ref
            , commitBackend = return ()
            , rollbackBackend = return ()
            , disconnectBackend = return ()
            }

-- |Mirror of the upgrade command: for every missing migration,
-- compute the migrations to apply and apply them.  Returns the
-- migration names in application order.
simulateUpgrade :: StoreData -> IO [Text]
simulateUpgrade storeData = do
  ref <- newIORef []
  let backend = recordingBackend ref
  migrationNames <- missingMigrations backend storeData
  forM_ migrationNames $ \name -> do
    let m = fromMaybe (error $ "missing migration " ++ show name)
                      (storeLookup storeData name)
    toApply <- migrationsToApply storeData backend m
    forM_ toApply (applyMigration backend)
  reverse <$> readIORef ref

tests :: IO [Test]
tests = do
  depth <- maybe defaultDepth read <$> lookupEnv "STRESS_DEPTH"

  let migrations = diamondLadder depth
      mapping = Map.fromList [ (mId m, m) | m <- migrations ]
      graph = either error id (depGraphFromMapping mapping)
      storeData = StoreData mapping graph

  start <- getCurrentTime
  applied <- simulateUpgrade storeData
  end <- getCurrentTime

  let elapsed = realToFrac (diffUTCTime end start) :: Double
      appliedIndex = Map.fromList (zip applied [(0 :: Int)..])
      indexOf name = fromMaybe (error $ "not applied: " ++ show name)
                               (Map.lookup name appliedIndex)
      inOrder m = all (\dep -> indexOf dep < indexOf (mId m)) (mDeps m)

  putStrLn $ "Non-linear upgrade of " ++ show (length migrations) ++
             " migrations (ladder depth " ++ show depth ++ ") took " ++
             show elapsed ++ "s"

  return [ "all migrations applied exactly once" ~:
             Map.keys mapping ~=? Map.keys appliedIndex
         , "applied count matches store size" ~:
             length migrations ~=? length applied
         , "dependencies applied before dependents" ~:
             assertBool "dependency applied after dependent"
                        (all inOrder migrations)
         , "non-linear upgrade completes in reasonable time" ~:
             assertBool ("took " ++ show elapsed ++ "s, limit " ++
                         show timeLimitSeconds ++ "s")
                        (elapsed < timeLimitSeconds)
         ]
