-- |
-- Module      : Stream.Type.UnfoldIterate
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

-- | Benchmarks for the unfoldIterate family of tree traversals, on the same
-- trees as "Stream.Type.ConcatIterate". They are in a separate module because
-- compiling both families in one module takes more than 500 MB of GHC heap.
module Stream.Type.UnfoldIterate
    ( benchmarks
    ) where

import Streamly.Internal.Data.Stream (Stream)
import Streamly.Internal.Data.Unfold (Unfold)

import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Unfold as Unfold

import Test.Tasty.Bench
import Stream.Type.Basic (benchIO)
import Stream.Type.Tree (Tree(..), kary, lambda, comb)
import Streamly.Benchmark.Common

-------------------------------------------------------------------------------
-- Traversals
-------------------------------------------------------------------------------

{-# INLINE sumTree #-}
sumTree :: Stream IO Int -> IO Int
sumTree = Stream.fold Fold.sum

{-# INLINE traversals #-}
traversals :: Tree -> [(String, IO Int)]
traversals tree =
    [ ("unfoldIterateMaybe", run Stream.unfoldIterateMaybe)
    , ("unfoldIterateMaybe_", run Stream.unfoldIterateMaybe_)
    , ("wideDfsUnfoldIterate", run Stream.wideDfsUnfoldIterate)
    , ("wideDfsUnfoldIterateRev", run Stream.wideDfsUnfoldIterateRev)
    , ("bfsUnfoldIterateMaybe", run Stream.bfsUnfoldIterateMaybe)
    , ("bfsUnfoldIterateRev", run Stream.bfsUnfoldIterateRev)
    ]

    where

    seed n = if hasChildren tree n then Just n else Nothing
    unf = Unfold.lmap (childRange tree) Unfold.enumerateFromToNum

    {-# INLINE run #-}
    run ::
           (  (Int -> Maybe Int)
           -> Unfold IO Int Int
           -> Stream IO Int
           -> Stream IO Int
           )
        -> IO Int
    run iter = sumTree $ iter seed unf (Stream.fromPure 0)

-------------------------------------------------------------------------------
-- Benchmarks
-------------------------------------------------------------------------------

-- | The benchmarks of the traversals of a tree, the traversals named in the
-- list use O(n) space on the tree.
{-# INLINE treeBenchmarks #-}
treeBenchmarks :: [String] -> Tree -> [(SpaceComplexity, Benchmark)]
treeBenchmarks spaceO_n tree =
    [ (space name, benchIO ("iterate/" ++ treeName tree ++ "/" ++ name) io)
    | (name, io) <- traversals tree
    ]

    where

    space name = if name `elem` spaceO_n then SpaceO_n else SpaceO_1

-- The names use the same prefix as "Stream.Type.ConcatIterate" so that the
-- reports list the two families together. On the k-ary trees, the BFS
-- traversals hold a level of the tree in memory, and DFS holds memory
-- proportional to the depth. On the lambda tree, unfoldIterateMaybe holds
-- memory proportional to the depth and unfoldIterateMaybe_ constant memory.
-- On the comb, both DFS traversals hold memory proportional to the depth.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size =
       treeBenchmarks bfs (kary "binary" 2 size)
    ++ treeBenchmarks bfs (kary "1000-ary" 1000 size)
    ++ treeBenchmarks ["unfoldIterateMaybe"] (lambda size)
    ++ treeBenchmarks
        ["unfoldIterateMaybe", "unfoldIterateMaybe_"] (comb size)

    where

    bfs = ["bfsUnfoldIterateMaybe", "bfsUnfoldIterateRev"]
