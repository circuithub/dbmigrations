{-# LANGUAGE OverloadedStrings #-}
-- |This module types and functions for representing a dependency
-- graph of arbitrary objects and functions for querying such graphs
-- to get dependency and reverse dependency information.
module Database.Schema.Migrations.Dependencies
    ( Dependable(..)
    , DependencyGraph(..)
    , mkDepGraph
    , dependencies
    , reverseDependencies
    )
where

import Data.List.NonEmpty ( toList )
import Data.Text ( Text )
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as T

import Algebra.Graph.AdjacencyMap ( AdjacencyMap, induce, stars, transpose )
import Algebra.Graph.AdjacencyMap.Algorithm ( reachable, topSort )

-- |'Dependable' objects supply a representation of their identifiers,
-- and a list of other objects upon which they depend.
class (Eq a, Ord a) => Dependable a where
    -- |The identifiers of the objects on which @a@ depends.
    depsOf :: a -> [Text]
    -- |The identifier of a 'Dependable' object.
    depId :: a -> Text

-- |A 'DependencyGraph' represents a collection of objects together
-- with a graph of their dependency relationships.  This is intended
-- to be used with instances of 'Dependable'.
data DependencyGraph a = DG { depGraphObjects :: [a]
                            -- ^ The objects the graph was built from.
                            , depGraph :: AdjacencyMap Text
                            -- ^ A directed graph of the objects'
                            -- dependency relationships, with an edge
                            -- from each object's identifier to the
                            -- identifier of each of its dependencies.
                            }

instance (Eq a) => Eq (DependencyGraph a) where
    g1 == g2 = depGraph g1 == depGraph g2

instance (Show a) => Show (DependencyGraph a) where
    show = show . depGraph

-- |Build a dependency graph from a list of 'Dependable's.  Return the
-- graph on success or return an error message if the graph cannot be
-- constructed (e.g., if the graph contains a cycle or the object
-- identifiers are not unique).
mkDepGraph :: (Dependable a) => [a] -> Either String (DependencyGraph a)
mkDepGraph objects
    | not (null duplicates) =
        Left $ "Invalid dependency graph; duplicate object identifiers: "
               <> T.unpack (T.intercalate ", " duplicates)
    | otherwise =
        case topSort theGraph of
          Left cyc -> Left $ "Invalid dependency graph; cycle detected: "
                             <> T.unpack (T.intercalate " -> " (toList cyc))
          Right _ -> Right DG { depGraphObjects = objects
                              , depGraph = theGraph
                              }
    where
      theGraph = stars [ (depId o, depsOf o) | o <- objects ]
      duplicates = Map.keys $ Map.filter (> 1) $
                   Map.fromListWith (+) [ (depId o, 1 :: Int) | o <- objects ]

-- |Given a dependency graph and an ID, return the IDs of objects that
-- the object depends on.  IDs are returned with least direct
-- dependencies first (i.e., the apply order).
dependencies :: (Dependable d) => DependencyGraph d -> Text -> [Text]
dependencies g = closureOf (depGraph g)

-- |Given a dependency graph and an ID, return the IDs of objects that
-- depend on it.  IDs are returned with least direct reverse
-- dependencies first (i.e., the revert order).
reverseDependencies :: (Dependable d) => DependencyGraph d -> Text -> [Text]
reverseDependencies g = closureOf (transpose $ depGraph g)

-- The transitive closure of a name: topologically sort the subgraph
-- reachable from it (obtaining the lexicographically smallest such
-- ordering, so the result is deterministic) and reverse the result so
-- that the deepest dependencies come first.  The name itself is the
-- unique source of the subgraph and is excluded from the result.
closureOf :: AdjacencyMap Text -> Text -> [Text]
closureOf g name =
    case topSort (induce (`Set.member` reach) g) of
      Right order -> reverse $ filter (/= name) order
      Left cyc -> error $ "BUG: dependency graph contains a cycle: "
                          <> T.unpack (T.intercalate " -> " (toList cyc))
    where
      reach = Set.fromList $ reachable g name
