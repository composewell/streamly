-- |
-- Module      : Stream.Type.ConcatIterate
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

-- | Benchmarks for the concatIterate family of tree traversals, on a tree held
-- in memory. The work per element is an addition, so the cost of the
-- traversal itself dominates.
module Stream.Type.ConcatIterate
    ( benchmarks
    ) where

import Streamly.Internal.Data.Stream (Stream)

import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Internal.Data.Stream as Stream

import Test.Tasty.Bench
import Stream.Type.Basic (benchIO)
import Stream.Type.Tree (Tree(..), kary, lambda, comb, kcomb)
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
    [ ("concatIterate", run Stream.concatIterate)
    , ("concatIterate_", run Stream.concatIterate_)
    , ("wideDfsConcatIterate", run Stream.wideDfsConcatIterate)
    , ("wideDfsConcatIterateRev", run Stream.wideDfsConcatIterateRev)
    , ("bfsConcatIterate", run Stream.bfsConcatIterate)
    , ("bfsConcatIterateRev", run Stream.bfsConcatIterateRev)
    ]

    where

    -- The range is matched strictly: a lazy pair would be a thunk that the
    -- children stream evaluates again at every step.
    children n
        | hasChildren tree n =
            case childRange tree n of
                (!from, !to) -> Just (Stream.enumerateFromTo from to)
        | otherwise = Nothing

    {-# INLINE run #-}
    run ::
           (  (Int -> Maybe (Stream IO Int))
           -> Stream IO Int
           -> Stream IO Int
           )
        -> IO Int
    run iter = sumTree $ iter children (Stream.fromPure 0)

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

-- On the k-ary trees, the BFS traversals hold a level of the tree in memory,
-- and DFS holds memory proportional to the depth. On the lambda tree,
-- concatIterate holds memory proportional to the depth and concatIterate_
-- constant memory. On the combs, both DFS traversals hold memory proportional
-- to the depth.
--
-- size is matched strictly. The functions of the trees use size at every
-- node; a boxed size can be unboxed again at every node, inside the
-- traversal loop, which saves and restores the live variables of the loop
-- around the unboxing.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks !size =
       treeBenchmarks bfs (kary "binary" 2 size)
    ++ treeBenchmarks bfs (kary "1000-ary" 1000 size)
    ++ treeBenchmarks ["concatIterate"] (lambda size)
    ++ treeBenchmarks ["concatIterate", "concatIterate_"] (comb size)
    ++ treeBenchmarks
        ["concatIterate", "concatIterate_"] (kcomb "comb-10" 10 16 size)

    where

    bfs = ["bfsConcatIterate", "bfsConcatIterateRev"]
