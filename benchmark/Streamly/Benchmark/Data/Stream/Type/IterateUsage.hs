-- |
-- Module      : Stream.Type.IterateUsage
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

-- | Benchmarks for the choices that the tree traversal guide,
-- docs/User/HowTo/tree-traversal.md, recommends: marking the leaves with
-- 'Nothing', binding a value used at every node strictly, and the visited
-- set of a graph traversal. Each benchmark has a counterpart that makes the
-- other choice; the counterparts of the leaf benchmarks are in
-- "Stream.Type.UnfoldIterate".
module Stream.Type.IterateUsage
    ( benchmarks
    ) where

import Data.IORef (atomicModifyIORef', newIORef)
import Streamly.Data.MutArray (MutArray)
import Streamly.Internal.Data.Stream (Stream)
import Streamly.Internal.Data.Unfold (Unfold)

import qualified Data.IntSet as IntSet
import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Data.MutArray as MutArray
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Unfold as Unfold

import Test.Tasty.Bench
import Stream.Type.Basic (benchIO)
import Stream.Type.Tree (Tree(..), kary)
import Streamly.Benchmark.Common

-------------------------------------------------------------------------------
-- Leaf marker
-------------------------------------------------------------------------------

-- | DFS and BFS with a seed function that returns 'Just' for every node, the
-- unfold generating no children for a leaf. The same traversals with
-- 'Nothing' for the leaves are in "Stream.Type.UnfoldIterate".
{-# INLINE leafBenchmarks #-}
leafBenchmarks :: Tree -> [(SpaceComplexity, Benchmark)]
leafBenchmarks tree =
    [ (SpaceO_1, bench1 "unfoldIterateMaybe-Just"
        $ run Stream.unfoldIterateMaybe Just unfAll)
    , (SpaceO_n, bench1 "bfsUnfoldIterateMaybe-Just"
        $ run Stream.bfsUnfoldIterateMaybe Just unfAll)
    ]

    where

    bench1 name =
        benchIO ("iterateUsage/leaf/" ++ treeName tree ++ "/" ++ name)

    range n = if hasChildren tree n then childRange tree n else (1, 0)
    unfAll = Unfold.lmap range Unfold.enumerateFromToNum

    -- The combinator is an argument so that the stream it returns is fused
    -- with the fold.
    {-# INLINE run #-}
    run ::
           (  (Int -> Maybe Int)
           -> Unfold IO Int Int
           -> Stream IO Int
           -> Stream IO Int
           )
        -> (Int -> Maybe Int)
        -> Unfold IO Int Int
        -> IO Int
    run iter f u = Stream.fold Fold.sum $ iter f u (Stream.fromPure 0)

-------------------------------------------------------------------------------
-- Values used at every node
-------------------------------------------------------------------------------

-- | The example of the guide: a complete 1000-ary tree of the nodes up to
-- maxNode, with maxNode bound lazily.
{-# NOINLINE traverseUpToLazy #-}
traverseUpToLazy :: Int -> IO Int
traverseUpToLazy maxNode =
    Stream.fold Fold.sum
        $ Stream.unfoldIterateMaybe_ seed children (Stream.fromPure 0)

    where

    seed n = if 1000 * n + 1000 <= maxNode then Just n else Nothing
    children =
        Unfold.lmap
            (\n -> (1000 * n + 1, 1000 * n + 1000))
            Unfold.enumerateFromToNum

-- | Same as 'traverseUpToLazy' but maxNode is bound strictly.
{-# NOINLINE traverseUpToStrict #-}
traverseUpToStrict :: Int -> IO Int
traverseUpToStrict !maxNode =
    Stream.fold Fold.sum
        $ Stream.unfoldIterateMaybe_ seed children (Stream.fromPure 0)

    where

    seed n = if 1000 * n + 1000 <= maxNode then Just n else Nothing
    children =
        Unfold.lmap
            (\n -> (1000 * n + 1, 1000 * n + 1000))
            Unfold.enumerateFromToNum

{-# INLINE strictBenchmarks #-}
strictBenchmarks :: Int -> [(SpaceComplexity, Benchmark)]
strictBenchmarks size =
    [ (SpaceO_1, bench1 "1000-ary/unfoldIterateMaybe_-lazy"
        $ traverseUpToLazy size)
    , (SpaceO_1, bench1 "1000-ary/unfoldIterateMaybe_-strict"
        $ traverseUpToStrict size)
    ]

    where

    bench1 name = benchIO ("iterateUsage/strict/" ++ name)

-------------------------------------------------------------------------------
-- Visited set of a graph
-------------------------------------------------------------------------------

-- | The neighbours of a node in a graph of size nodes with 3 edges per
-- node. Every node is reachable from node 0 through the edges n -> n + 1.
{-# INLINE adjacent #-}
adjacent :: Int -> Int -> [Int]
adjacent size n =
    [(n + 1) `rem` size, (2 * n + 1) `rem` size, (3 * n + 2) `rem` size]

-- | BFS over the graph from node 0, with the visited set given by the
-- function that marks a node and returns whether it was not visited.
{-# INLINE bfsGraph #-}
bfsGraph :: Int -> (Int -> IO Bool) -> IO Int
bfsGraph size visit =
    Stream.fold Fold.sum
        $ Stream.bfsConcatIterate next (Stream.fromPure 0)

    where

    next :: Int -> Maybe (Stream IO Int)
    next x = Just $ Stream.filterM visit (Stream.fromList (adjacent size x))

{-# NOINLINE bfsIntSet #-}
bfsIntSet :: Int -> IO Int
bfsIntSet size = do
    ref <- newIORef (IntSet.singleton 0)
    let visit x = atomicModifyIORef' ref $ \s ->
            if IntSet.member x s then (s, False) else (IntSet.insert x s, True)
    bfsGraph size visit

{-# NOINLINE bfsBitmap #-}
bfsBitmap :: Int -> IO Int
bfsBitmap size = do
    arr :: MutArray Bool <- MutArray.fromListN size (replicate size False)
    MutArray.modifyIndex 0 arr (const (True, ()))
    let visit x = MutArray.modifyIndex x arr (\b -> (True, not b))
    bfsGraph size visit

{-# INLINE graphBenchmarks #-}
graphBenchmarks :: Int -> [(SpaceComplexity, Benchmark)]
graphBenchmarks size =
    [ (SpaceO_n, bench1 "bfsConcatIterate-IntSet" $ bfsIntSet size)
    , (SpaceO_n, bench1 "bfsConcatIterate-bitmap" $ bfsBitmap size)
    ]

    where

    bench1 name = benchIO ("iterateUsage/graph/" ++ name)

-------------------------------------------------------------------------------
-- Benchmarks
-------------------------------------------------------------------------------

-- | size is matched strictly, see "Stream.Type.UnfoldIterate".
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks !size =
       leafBenchmarks (kary "binary" 2 size)
    ++ leafBenchmarks (kary "1000-ary" 1000 size)
    ++ strictBenchmarks size
    ++ graphBenchmarks size
