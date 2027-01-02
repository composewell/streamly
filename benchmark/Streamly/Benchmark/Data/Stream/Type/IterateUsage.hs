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
import Data.IntSet (IntSet)
import Streamly.Data.MutArray (MutArray)
import Streamly.Internal.Data.Stream
    ( Frontier
    , InnerStack
    , Step
    , Stream
    , UnfoldStack
    )
import Streamly.Internal.Data.Unfold (Unfold)

import qualified Data.IntSet as IntSet
import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Data.MutArray as MutArray
import qualified Streamly.Internal.Data.Producer as Producer
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Unfold as Unfold

import Test.Tasty.Bench
import Stream.Type.Basic (benchIO)
import Stream.Type.Tree (Tree(..), kary)
import Streamly.Benchmark.Common
import Fusion.Plugin.Types

-------------------------------------------------------------------------------
-- Leaf marker
-------------------------------------------------------------------------------

-- | DFS or BFS with a seed function that returns 'Just' for every node, the
-- unfold generating no children for a leaf. The same traversals with
-- 'Nothing' for the leaves are in "Stream.Type.UnfoldIterate". The combinator
-- is an argument so that the stream it returns is fused with the fold.
{-# INLINE runJustLeaves #-}
runJustLeaves ::
       (  (Int -> Maybe Int)
       -> Unfold IO Int Int
       -> Stream IO Int
       -> Stream IO Int
       )
    -> Tree
    -> IO Int
runJustLeaves iter tree =
    Stream.fold Fold.sum $ iter Just unfAll (Stream.fromPure 0)

    where

    range n = if hasChildren tree n then childRange tree n else (1, 0)
    unfAll = Unfold.lmap range Unfold.enumerateFromToNum

{-# ANN unfoldIterateMaybe_BinaryTree_JustLeaves (PermitPatternMatches
    [''InnerStack,''Producer.EnumToState,''Int]) #-}
{-# ANN unfoldIterateMaybe_BinaryTree_JustLeaves (PermitConstructions
    [''InnerStack,''Producer.EnumToState,''Int]) #-}
{-# NOINLINE unfoldIterateMaybe_BinaryTree_JustLeaves #-}
unfoldIterateMaybe_BinaryTree_JustLeaves :: Int -> Int -> IO Int
unfoldIterateMaybe_BinaryTree_JustLeaves !size _ =
    runJustLeaves Stream.unfoldIterateMaybe (kary 2 size)

{-# ANN bfsUnfoldIterateMaybe_BinaryTree_JustLeaves (PermitPatternMatches
    [''Frontier,''Int]) #-}
{-# ANN bfsUnfoldIterateMaybe_BinaryTree_JustLeaves (PermitConstructions
    [''Int,''Frontier]) #-}
{-# NOINLINE bfsUnfoldIterateMaybe_BinaryTree_JustLeaves #-}
bfsUnfoldIterateMaybe_BinaryTree_JustLeaves :: Int -> Int -> IO Int
bfsUnfoldIterateMaybe_BinaryTree_JustLeaves !size _ =
    runJustLeaves Stream.bfsUnfoldIterateMaybe (kary 2 size)

{-# ANN unfoldIterateMaybe_Kary1000Tree_JustLeaves (PermitPatternMatches
    [''InnerStack,''Producer.EnumToState,''Int]) #-}
{-# ANN unfoldIterateMaybe_Kary1000Tree_JustLeaves (PermitConstructions
    [''InnerStack,''Producer.EnumToState,''Int]) #-}
{-# NOINLINE unfoldIterateMaybe_Kary1000Tree_JustLeaves #-}
unfoldIterateMaybe_Kary1000Tree_JustLeaves :: Int -> Int -> IO Int
unfoldIterateMaybe_Kary1000Tree_JustLeaves !size _ =
    runJustLeaves Stream.unfoldIterateMaybe (kary 1000 size)

{-# ANN bfsUnfoldIterateMaybe_Kary1000Tree_JustLeaves (PermitPatternMatches
    [''Frontier,''Int]) #-}
{-# ANN bfsUnfoldIterateMaybe_Kary1000Tree_JustLeaves (PermitConstructions
    [''Int,''Frontier]) #-}
{-# NOINLINE bfsUnfoldIterateMaybe_Kary1000Tree_JustLeaves #-}
bfsUnfoldIterateMaybe_Kary1000Tree_JustLeaves :: Int -> Int -> IO Int
bfsUnfoldIterateMaybe_Kary1000Tree_JustLeaves !size _ =
    runJustLeaves Stream.bfsUnfoldIterateMaybe (kary 1000 size)

-------------------------------------------------------------------------------
-- Values used at every node
-------------------------------------------------------------------------------

-- | The example of the guide: a complete 1000-ary tree of the nodes up to
-- maxNode, with maxNode bound lazily.
{-# ANN unfoldIterateMaybe__Kary1000Tree_LazyBound (PermitPatternMatches
    [''UnfoldStack,''Int,''Producer.EnumToState]) #-}
{-# ANN unfoldIterateMaybe__Kary1000Tree_LazyBound (PermitConstructions
    [''Producer.EnumToState,''UnfoldStack,''Int]) #-}
{-# NOINLINE unfoldIterateMaybe__Kary1000Tree_LazyBound #-}
unfoldIterateMaybe__Kary1000Tree_LazyBound :: Int -> Int -> IO Int
unfoldIterateMaybe__Kary1000Tree_LazyBound maxNode _ =
    Stream.fold Fold.sum
        $ Stream.unfoldIterateMaybe_ seed children (Stream.fromPure 0)

    where

    seed n = if 1000 * n + 1000 <= maxNode then Just n else Nothing
    children =
        Unfold.lmap
            (\n -> (1000 * n + 1, 1000 * n + 1000))
            Unfold.enumerateFromToNum

-- | Same as 'unfoldIterateMaybe__Kary1000Tree_LazyBound' but maxNode is bound
-- strictly.
{-# ANN unfoldIterateMaybe__Kary1000Tree_StrictBound (PermitPatternMatches
    [''UnfoldStack,''Int,''Producer.EnumToState]) #-}
{-# ANN unfoldIterateMaybe__Kary1000Tree_StrictBound (PermitConstructions
    [''Producer.EnumToState,''UnfoldStack,''Int]) #-}
{-# NOINLINE unfoldIterateMaybe__Kary1000Tree_StrictBound #-}
unfoldIterateMaybe__Kary1000Tree_StrictBound :: Int -> Int -> IO Int
unfoldIterateMaybe__Kary1000Tree_StrictBound !maxNode _ =
    Stream.fold Fold.sum
        $ Stream.unfoldIterateMaybe_ seed children (Stream.fromPure 0)

    where

    seed n = if 1000 * n + 1000 <= maxNode then Just n else Nothing
    children =
        Unfold.lmap
            (\n -> (1000 * n + 1, 1000 * n + 1000))
            Unfold.enumerateFromToNum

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

{-# ANN bfsConcatIterate_Graph_IntSet (PermitPatternMatches
    [''Bool,''Int,''IntSet,''(,),''[],''Step,''Stream]) #-}
{-# ANN bfsConcatIterate_Graph_IntSet (PermitConstructions
    [''Step,''Int,''(,),''[],''Stream]) #-}
{-# NOINLINE bfsConcatIterate_Graph_IntSet #-}
bfsConcatIterate_Graph_IntSet :: Int -> Int -> IO Int
bfsConcatIterate_Graph_IntSet size _ = do
    ref <- newIORef (IntSet.singleton 0)
    let visit x = atomicModifyIORef' ref $ \s ->
            if IntSet.member x s then (s, False) else (IntSet.insert x s, True)
    bfsGraph size visit

{-# ANN bfsConcatIterate_Graph_Bitmap (PermitPatternMatches
    [''Bool,''IO,''[],''Int,''Step,''Stream]) #-}
{-# ANN bfsConcatIterate_Graph_Bitmap (PermitConstructions
    [''[],''Step,''Int,''Stream]) #-}
{-# NOINLINE bfsConcatIterate_Graph_Bitmap #-}
bfsConcatIterate_Graph_Bitmap :: Int -> Int -> IO Int
bfsConcatIterate_Graph_Bitmap size _ = do
    arr :: MutArray Bool <- MutArray.fromListN size (replicate size False)
    MutArray.modifyIndex 0 arr (const (True, ()))
    let visit x = MutArray.modifyIndex x arr (\b -> (True, not b))
    bfsGraph size visit

-------------------------------------------------------------------------------
-- Benchmarks
-------------------------------------------------------------------------------

-- | See "Naming benchmarks" in docs/Developer/Benchmarks.md.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size =
    [ (SpaceO_1, benchIO "unfoldIterateMaybe_BinaryTree_JustLeaves" $
          unfoldIterateMaybe_BinaryTree_JustLeaves size)
    , (SpaceO_n, benchIO "bfsUnfoldIterateMaybe_BinaryTree_JustLeaves" $
          bfsUnfoldIterateMaybe_BinaryTree_JustLeaves size)
    , (SpaceO_1, benchIO "unfoldIterateMaybe_Kary1000Tree_JustLeaves" $
          unfoldIterateMaybe_Kary1000Tree_JustLeaves size)
    , (SpaceO_n, benchIO "bfsUnfoldIterateMaybe_Kary1000Tree_JustLeaves" $
          bfsUnfoldIterateMaybe_Kary1000Tree_JustLeaves size)
    , (SpaceO_1, benchIO "unfoldIterateMaybe__Kary1000Tree_LazyBound" $
          unfoldIterateMaybe__Kary1000Tree_LazyBound size)
    , (SpaceO_1, benchIO "unfoldIterateMaybe__Kary1000Tree_StrictBound" $
          unfoldIterateMaybe__Kary1000Tree_StrictBound size)
    , (SpaceO_n, benchIO "bfsConcatIterate_Graph_IntSet" $
          bfsConcatIterate_Graph_IntSet size)
    , (SpaceO_n, benchIO "bfsConcatIterate_Graph_Bitmap" $
          bfsConcatIterate_Graph_Bitmap size)
    ]
