{-# LANGUAGE OverloadedStrings #-}
module DependencyTest
    ( tests
    )
where

import Data.Either ( isLeft )
import Data.Text ( Text )

import Test.HUnit
import qualified Algebra.Graph.AdjacencyMap as AM

import Database.Schema.Migrations.Dependencies
import Common

tests :: [Test]
tests = depGraphTests ++ cycleDetectionTests ++ dependencyTests

type DepGraphTestCase = ([TestDependable], Either String (DependencyGraph TestDependable))

depGraphTestCases :: [DepGraphTestCase]
depGraphTestCases = [ ( []
                      , Right $ DG [] AM.empty
                      )
                    , ( [first, second]
                      , Right $ DG [first, second]
                                   (AM.stars [ ("first", [])
                                             , ("second", ["first"])
                                             ])
                      )
                    , ( [cycleFirst, cycleSecond]
                      , Left "Invalid dependency graph; cycle detected: second -> first")
                    , ( [first, TD "first" ["second"], second]
                      , Left "Invalid dependency graph; duplicate object identifiers: first")
                    ]
    where
      first = TD "first" []
      second = TD "second" ["first"]
      cycleFirst = TD "first" ["second"]
      cycleSecond = TD "second" ["first"]

depGraphTests :: [Test]
depGraphTests = map mkDepGraphTest depGraphTestCases

mkDepGraphTest :: DepGraphTestCase -> Test
mkDepGraphTest (input, expected) = expected ~=? mkDepGraph input

-- |Test cases for cycle detection during graph construction: the
-- input objects and whether they contain a dependency cycle.
type CycleTestCase = ([TestDependable], Bool)

cycleTestCases :: [CycleTestCase]
cycleTestCases = [ ([], False)
                 , ([TD "one" ["two"], TD "two" []], False)
                 , ([ TD "one" ["two"], TD "two" [], TD "three" ["one"]
                    , TD "four" ["one"]], False)
                 , ([TD "one" ["one"]], True)
                 , ([ TD "one" ["two"], TD "two" ["three"], TD "three" ["one"]
                    , TD "four" ["one"]], True)
                 , ([ TD "one" [], TD "two" ["one", "three"]
                    , TD "three" ["four", "two"], TD "four" []], True)
                 -- These graphs would contain a loop if they were
                 -- undirected, but they do not contain a directed
                 -- cycle.
                 , ([ TD "one" ["two", "three"], TD "two" ["four"]
                    , TD "three" ["two"], TD "four" []], False)
                 , ([ TD "flub" ["test.db"], TD "test.db" ["test2", "test3"]
                    , TD "test2" ["test1"], TD "test3" ["test2"]
                    , TD "test1" []], False)
                 ]

cycleDetectionTests :: [Test]
cycleDetectionTests = map mkCycleTest cycleTestCases
    where
      mkCycleTest (input, expected) =
          ("cycle detection: " ++ show input) ~:
          expected ~=? isLeft (mkDepGraph input)

data Direction = Forward | Reverse deriving (Show)
type DependencyTestCase = ([TestDependable], Text, Direction, [Text])

dependencyTestCases :: [DependencyTestCase]
dependencyTestCases = [ ([TD "first" []], "first", Forward, [])
                      , ([TD "first" []], "first", Reverse, [])

                      , ([TD "first" ["second"], TD "second" []], "first", Forward, ["second"])
                      , ([TD "first" ["second"], TD "second" []], "second", Reverse, ["first"])
                      , ([TD "first" ["second"], TD "second" ["third"], TD "third" []], "first", Forward, ["third", "second"])
                      , ([TD "first" ["second"], TD "second" ["third"], TD "third" [], TD "fourth" ["third"]]
                        , "first", Forward, ["third", "second"])
                      , ([TD "first" [], TD "second" ["first"]]
                        , "first", Reverse, ["second"])
                      , ([TD "first" [], TD "second" ["first"], TD "third" ["second"]]
                        , "first", Reverse, ["third", "second"])
                      , ([TD "first" [], TD "second" ["first"], TD "third" ["second"], TD "fourth" ["second"]]
                        , "first", Reverse, ["third", "fourth", "second"])
                      , ([ TD "first" ["second"], TD "second" ["third", "fifth"], TD "third" ["fourth"]
                         , TD "fifth" ["third"], TD "fourth" []]
                        , "first", Forward, ["fourth", "third", "fifth", "second"])
                      ]

fromRight :: Either a b -> b
fromRight (Left _) = error "Got a Left value"
fromRight (Right v) = v

mkDependencyTest :: DependencyTestCase -> Test
mkDependencyTest testCase@(deps, a, dir, expected) =
    let f = case dir of
              Forward -> dependencies
              Reverse -> reverseDependencies
    in (show testCase) ~: expected ~=? f (fromRight $ mkDepGraph deps) a

dependencyTests :: [Test]
dependencyTests = map mkDependencyTest dependencyTestCases
