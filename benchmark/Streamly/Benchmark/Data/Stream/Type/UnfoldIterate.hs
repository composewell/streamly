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

import qualified Streamly.Internal.Data.Fold as Fold
import qualified Streamly.Internal.Data.Refold.Type as Refold
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Unfold as Unfold

import Test.Tasty.Bench
import Stream.Type.Basic (benchIO)
import Stream.Type.Tree (Tree(..), kary, lambda, comb, kcomb)
import Streamly.Benchmark.Common

-------------------------------------------------------------------------------
-- Traversals
-------------------------------------------------------------------------------

{-# INLINE seedOf #-}
seedOf :: Tree -> Int -> Maybe Int
seedOf tree n = if hasChildren tree n then Just n else Nothing

{-# INLINE childrenOf #-}
childrenOf :: Tree -> Unfold IO Int Int
childrenOf tree = Unfold.lmap (childRange tree) Unfold.enumerateFromToNum

-- | Traverse the tree from the root 0 with the given combinator and sum the
-- nodes.
{-# INLINE runIterate #-}
runIterate ::
       (  (Int -> Maybe Int)
       -> Unfold IO Int Int
       -> Stream IO Int
       -> Stream IO Int
       )
    -> Tree
    -> IO Int
runIterate iter tree =
    Stream.fold Fold.sum
        $ iter (seedOf tree) (childrenOf tree) (Stream.fromPure 0)

-- The childRange of the lambda and comb trees has a separate case for the
-- root. GHC can then build the state of the children unfold in both branches
-- and pass it to a join point that it does not inline, which allocates the
-- state for every node. foldUnfoldTreeWith calls inject inside the loop over
-- the children to avoid this; when it called inject before the loop, it
-- allocated 10 MB on the lambda tree.
{-# INLINE runFoldUnfoldTreeWith #-}
runFoldUnfoldTreeWith :: Tree -> IO Int
runFoldUnfoldTreeWith tree =
    Stream.foldUnfoldTreeWith (seedOf tree) (childrenOf tree) sumNode 0

    where

    sumNode b results = (b +) <$> Stream.fold Fold.sum results

{-# INLINE runFoldUnfoldTree #-}
runFoldUnfoldTree :: Tree -> IO Int
runFoldUnfoldTree tree =
    Stream.foldUnfoldTree (seedOf tree) (childrenOf tree) sumNode 0

    where

    sumNode b = (b +) <$> Fold.sum

{-# INLINE runRefoldUnfoldTree #-}
runRefoldUnfoldTree :: Tree -> IO Int
runRefoldUnfoldTree tree =
    Stream.refoldUnfoldTree
        (seedOf tree) (childrenOf tree) (Refold.foldl' (+)) 0

-- | unfoldTreeEvents_ folded bottom up with refoldTreeEvents, to the same
-- result as foldUnfoldTreeWith.
{-# INLINE runUnfoldTreeEvents #-}
runUnfoldTreeEvents :: Tree -> IO Int
runUnfoldTreeEvents tree =
    Stream.fold (Fold.refoldTreeEvents (Refold.foldl' (+)) Fold.sum)
        $ Stream.unfoldTreeEvents_
            (seedOf tree) (childrenOf tree) (Stream.fromPure 0)

-- The actions are named <combinator>_<tree>. size is matched strictly. The
-- functions of the trees use size at every node; a boxed size can be unboxed
-- again at every node, inside the traversal loop, which saves and restores
-- the live variables of the loop around the unboxing.

{-# NOINLINE unfoldIterateMaybe_BinaryTree #-}
unfoldIterateMaybe_BinaryTree :: Int -> Int -> IO Int
unfoldIterateMaybe_BinaryTree !size _ =
    runIterate Stream.unfoldIterateMaybe (kary 2 size)

{-# NOINLINE unfoldIterateMaybe__BinaryTree #-}
unfoldIterateMaybe__BinaryTree :: Int -> Int -> IO Int
unfoldIterateMaybe__BinaryTree !size _ =
    runIterate Stream.unfoldIterateMaybe_ (kary 2 size)

{-# NOINLINE wideDfsUnfoldIterate_BinaryTree #-}
wideDfsUnfoldIterate_BinaryTree :: Int -> Int -> IO Int
wideDfsUnfoldIterate_BinaryTree !size _ =
    runIterate Stream.wideDfsUnfoldIterate (kary 2 size)

{-# NOINLINE wideDfsUnfoldIterateRev_BinaryTree #-}
wideDfsUnfoldIterateRev_BinaryTree :: Int -> Int -> IO Int
wideDfsUnfoldIterateRev_BinaryTree !size _ =
    runIterate Stream.wideDfsUnfoldIterateRev (kary 2 size)

{-# NOINLINE bfsUnfoldIterateMaybe_BinaryTree #-}
bfsUnfoldIterateMaybe_BinaryTree :: Int -> Int -> IO Int
bfsUnfoldIterateMaybe_BinaryTree !size _ =
    runIterate Stream.bfsUnfoldIterateMaybe (kary 2 size)

{-# NOINLINE bfsUnfoldIterateRev_BinaryTree #-}
bfsUnfoldIterateRev_BinaryTree :: Int -> Int -> IO Int
bfsUnfoldIterateRev_BinaryTree !size _ =
    runIterate Stream.bfsUnfoldIterateRev (kary 2 size)

{-# NOINLINE foldUnfoldTreeWith_BinaryTree #-}
foldUnfoldTreeWith_BinaryTree :: Int -> Int -> IO Int
foldUnfoldTreeWith_BinaryTree !size _ =
    runFoldUnfoldTreeWith (kary 2 size)

{-# NOINLINE foldUnfoldTree_BinaryTree #-}
foldUnfoldTree_BinaryTree :: Int -> Int -> IO Int
foldUnfoldTree_BinaryTree !size _ =
    runFoldUnfoldTree (kary 2 size)

{-# NOINLINE refoldUnfoldTree_BinaryTree #-}
refoldUnfoldTree_BinaryTree :: Int -> Int -> IO Int
refoldUnfoldTree_BinaryTree !size _ =
    runRefoldUnfoldTree (kary 2 size)

{-# NOINLINE unfoldTreeEvents__BinaryTree #-}
unfoldTreeEvents__BinaryTree :: Int -> Int -> IO Int
unfoldTreeEvents__BinaryTree !size _ =
    runUnfoldTreeEvents (kary 2 size)

{-# NOINLINE unfoldIterateMaybe_Kary1000Tree #-}
unfoldIterateMaybe_Kary1000Tree :: Int -> Int -> IO Int
unfoldIterateMaybe_Kary1000Tree !size _ =
    runIterate Stream.unfoldIterateMaybe (kary 1000 size)

{-# NOINLINE unfoldIterateMaybe__Kary1000Tree #-}
unfoldIterateMaybe__Kary1000Tree :: Int -> Int -> IO Int
unfoldIterateMaybe__Kary1000Tree !size _ =
    runIterate Stream.unfoldIterateMaybe_ (kary 1000 size)

{-# NOINLINE wideDfsUnfoldIterate_Kary1000Tree #-}
wideDfsUnfoldIterate_Kary1000Tree :: Int -> Int -> IO Int
wideDfsUnfoldIterate_Kary1000Tree !size _ =
    runIterate Stream.wideDfsUnfoldIterate (kary 1000 size)

{-# NOINLINE wideDfsUnfoldIterateRev_Kary1000Tree #-}
wideDfsUnfoldIterateRev_Kary1000Tree :: Int -> Int -> IO Int
wideDfsUnfoldIterateRev_Kary1000Tree !size _ =
    runIterate Stream.wideDfsUnfoldIterateRev (kary 1000 size)

{-# NOINLINE bfsUnfoldIterateMaybe_Kary1000Tree #-}
bfsUnfoldIterateMaybe_Kary1000Tree :: Int -> Int -> IO Int
bfsUnfoldIterateMaybe_Kary1000Tree !size _ =
    runIterate Stream.bfsUnfoldIterateMaybe (kary 1000 size)

{-# NOINLINE bfsUnfoldIterateRev_Kary1000Tree #-}
bfsUnfoldIterateRev_Kary1000Tree :: Int -> Int -> IO Int
bfsUnfoldIterateRev_Kary1000Tree !size _ =
    runIterate Stream.bfsUnfoldIterateRev (kary 1000 size)

{-# NOINLINE foldUnfoldTreeWith_Kary1000Tree #-}
foldUnfoldTreeWith_Kary1000Tree :: Int -> Int -> IO Int
foldUnfoldTreeWith_Kary1000Tree !size _ =
    runFoldUnfoldTreeWith (kary 1000 size)

{-# NOINLINE foldUnfoldTree_Kary1000Tree #-}
foldUnfoldTree_Kary1000Tree :: Int -> Int -> IO Int
foldUnfoldTree_Kary1000Tree !size _ =
    runFoldUnfoldTree (kary 1000 size)

{-# NOINLINE refoldUnfoldTree_Kary1000Tree #-}
refoldUnfoldTree_Kary1000Tree :: Int -> Int -> IO Int
refoldUnfoldTree_Kary1000Tree !size _ =
    runRefoldUnfoldTree (kary 1000 size)

{-# NOINLINE unfoldTreeEvents__Kary1000Tree #-}
unfoldTreeEvents__Kary1000Tree :: Int -> Int -> IO Int
unfoldTreeEvents__Kary1000Tree !size _ =
    runUnfoldTreeEvents (kary 1000 size)

{-# NOINLINE unfoldIterateMaybe_LambdaTree #-}
unfoldIterateMaybe_LambdaTree :: Int -> Int -> IO Int
unfoldIterateMaybe_LambdaTree !size _ =
    runIterate Stream.unfoldIterateMaybe (lambda size)

{-# NOINLINE unfoldIterateMaybe__LambdaTree #-}
unfoldIterateMaybe__LambdaTree :: Int -> Int -> IO Int
unfoldIterateMaybe__LambdaTree !size _ =
    runIterate Stream.unfoldIterateMaybe_ (lambda size)

{-# NOINLINE wideDfsUnfoldIterate_LambdaTree #-}
wideDfsUnfoldIterate_LambdaTree :: Int -> Int -> IO Int
wideDfsUnfoldIterate_LambdaTree !size _ =
    runIterate Stream.wideDfsUnfoldIterate (lambda size)

{-# NOINLINE wideDfsUnfoldIterateRev_LambdaTree #-}
wideDfsUnfoldIterateRev_LambdaTree :: Int -> Int -> IO Int
wideDfsUnfoldIterateRev_LambdaTree !size _ =
    runIterate Stream.wideDfsUnfoldIterateRev (lambda size)

{-# NOINLINE bfsUnfoldIterateMaybe_LambdaTree #-}
bfsUnfoldIterateMaybe_LambdaTree :: Int -> Int -> IO Int
bfsUnfoldIterateMaybe_LambdaTree !size _ =
    runIterate Stream.bfsUnfoldIterateMaybe (lambda size)

{-# NOINLINE bfsUnfoldIterateRev_LambdaTree #-}
bfsUnfoldIterateRev_LambdaTree :: Int -> Int -> IO Int
bfsUnfoldIterateRev_LambdaTree !size _ =
    runIterate Stream.bfsUnfoldIterateRev (lambda size)

{-# NOINLINE foldUnfoldTreeWith_LambdaTree #-}
foldUnfoldTreeWith_LambdaTree :: Int -> Int -> IO Int
foldUnfoldTreeWith_LambdaTree !size _ =
    runFoldUnfoldTreeWith (lambda size)

{-# NOINLINE foldUnfoldTree_LambdaTree #-}
foldUnfoldTree_LambdaTree :: Int -> Int -> IO Int
foldUnfoldTree_LambdaTree !size _ =
    runFoldUnfoldTree (lambda size)

{-# NOINLINE refoldUnfoldTree_LambdaTree #-}
refoldUnfoldTree_LambdaTree :: Int -> Int -> IO Int
refoldUnfoldTree_LambdaTree !size _ =
    runRefoldUnfoldTree (lambda size)

{-# NOINLINE unfoldTreeEvents__LambdaTree #-}
unfoldTreeEvents__LambdaTree :: Int -> Int -> IO Int
unfoldTreeEvents__LambdaTree !size _ =
    runUnfoldTreeEvents (lambda size)

{-# NOINLINE unfoldIterateMaybe_CombTree #-}
unfoldIterateMaybe_CombTree :: Int -> Int -> IO Int
unfoldIterateMaybe_CombTree !size _ =
    runIterate Stream.unfoldIterateMaybe (comb size)

{-# NOINLINE unfoldIterateMaybe__CombTree #-}
unfoldIterateMaybe__CombTree :: Int -> Int -> IO Int
unfoldIterateMaybe__CombTree !size _ =
    runIterate Stream.unfoldIterateMaybe_ (comb size)

{-# NOINLINE wideDfsUnfoldIterate_CombTree #-}
wideDfsUnfoldIterate_CombTree :: Int -> Int -> IO Int
wideDfsUnfoldIterate_CombTree !size _ =
    runIterate Stream.wideDfsUnfoldIterate (comb size)

{-# NOINLINE wideDfsUnfoldIterateRev_CombTree #-}
wideDfsUnfoldIterateRev_CombTree :: Int -> Int -> IO Int
wideDfsUnfoldIterateRev_CombTree !size _ =
    runIterate Stream.wideDfsUnfoldIterateRev (comb size)

{-# NOINLINE bfsUnfoldIterateMaybe_CombTree #-}
bfsUnfoldIterateMaybe_CombTree :: Int -> Int -> IO Int
bfsUnfoldIterateMaybe_CombTree !size _ =
    runIterate Stream.bfsUnfoldIterateMaybe (comb size)

{-# NOINLINE bfsUnfoldIterateRev_CombTree #-}
bfsUnfoldIterateRev_CombTree :: Int -> Int -> IO Int
bfsUnfoldIterateRev_CombTree !size _ =
    runIterate Stream.bfsUnfoldIterateRev (comb size)

{-# NOINLINE foldUnfoldTreeWith_CombTree #-}
foldUnfoldTreeWith_CombTree :: Int -> Int -> IO Int
foldUnfoldTreeWith_CombTree !size _ =
    runFoldUnfoldTreeWith (comb size)

{-# NOINLINE foldUnfoldTree_CombTree #-}
foldUnfoldTree_CombTree :: Int -> Int -> IO Int
foldUnfoldTree_CombTree !size _ =
    runFoldUnfoldTree (comb size)

{-# NOINLINE refoldUnfoldTree_CombTree #-}
refoldUnfoldTree_CombTree :: Int -> Int -> IO Int
refoldUnfoldTree_CombTree !size _ =
    runRefoldUnfoldTree (comb size)

{-# NOINLINE unfoldTreeEvents__CombTree #-}
unfoldTreeEvents__CombTree :: Int -> Int -> IO Int
unfoldTreeEvents__CombTree !size _ =
    runUnfoldTreeEvents (comb size)

{-# NOINLINE unfoldIterateMaybe_Comb10Tree #-}
unfoldIterateMaybe_Comb10Tree :: Int -> Int -> IO Int
unfoldIterateMaybe_Comb10Tree !size _ =
    runIterate Stream.unfoldIterateMaybe (kcomb 10 16 size)

{-# NOINLINE unfoldIterateMaybe__Comb10Tree #-}
unfoldIterateMaybe__Comb10Tree :: Int -> Int -> IO Int
unfoldIterateMaybe__Comb10Tree !size _ =
    runIterate Stream.unfoldIterateMaybe_ (kcomb 10 16 size)

{-# NOINLINE wideDfsUnfoldIterate_Comb10Tree #-}
wideDfsUnfoldIterate_Comb10Tree :: Int -> Int -> IO Int
wideDfsUnfoldIterate_Comb10Tree !size _ =
    runIterate Stream.wideDfsUnfoldIterate (kcomb 10 16 size)

{-# NOINLINE wideDfsUnfoldIterateRev_Comb10Tree #-}
wideDfsUnfoldIterateRev_Comb10Tree :: Int -> Int -> IO Int
wideDfsUnfoldIterateRev_Comb10Tree !size _ =
    runIterate Stream.wideDfsUnfoldIterateRev (kcomb 10 16 size)

{-# NOINLINE bfsUnfoldIterateMaybe_Comb10Tree #-}
bfsUnfoldIterateMaybe_Comb10Tree :: Int -> Int -> IO Int
bfsUnfoldIterateMaybe_Comb10Tree !size _ =
    runIterate Stream.bfsUnfoldIterateMaybe (kcomb 10 16 size)

{-# NOINLINE bfsUnfoldIterateRev_Comb10Tree #-}
bfsUnfoldIterateRev_Comb10Tree :: Int -> Int -> IO Int
bfsUnfoldIterateRev_Comb10Tree !size _ =
    runIterate Stream.bfsUnfoldIterateRev (kcomb 10 16 size)

{-# NOINLINE foldUnfoldTreeWith_Comb10Tree #-}
foldUnfoldTreeWith_Comb10Tree :: Int -> Int -> IO Int
foldUnfoldTreeWith_Comb10Tree !size _ =
    runFoldUnfoldTreeWith (kcomb 10 16 size)

{-# NOINLINE foldUnfoldTree_Comb10Tree #-}
foldUnfoldTree_Comb10Tree :: Int -> Int -> IO Int
foldUnfoldTree_Comb10Tree !size _ =
    runFoldUnfoldTree (kcomb 10 16 size)

{-# NOINLINE refoldUnfoldTree_Comb10Tree #-}
refoldUnfoldTree_Comb10Tree :: Int -> Int -> IO Int
refoldUnfoldTree_Comb10Tree !size _ =
    runRefoldUnfoldTree (kcomb 10 16 size)

{-# NOINLINE unfoldTreeEvents__Comb10Tree #-}
unfoldTreeEvents__Comb10Tree :: Int -> Int -> IO Int
unfoldTreeEvents__Comb10Tree !size _ =
    runUnfoldTreeEvents (kcomb 10 16 size)

-------------------------------------------------------------------------------
-- Benchmarks
-------------------------------------------------------------------------------

-- On the k-ary trees, the BFS traversals hold a level of the tree in memory,
-- and DFS holds memory proportional to the depth. On the lambda tree,
-- unfoldIterateMaybe holds memory proportional to the depth and
-- unfoldIterateMaybe_ constant memory. On the combs, both DFS traversals hold
-- memory proportional to the depth. foldUnfoldTree and foldUnfoldTreeWith use
-- stack proportional to the depth, refoldUnfoldTree heap proportional to the
-- depth. unfoldTreeEvents_ uses heap proportional to the depth.
--
-- See "Naming benchmarks" in docs/Developer/Benchmarks.md.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size =
    [ (SpaceO_1, benchIO "unfoldIterateMaybe_BinaryTree" $
          unfoldIterateMaybe_BinaryTree size)
    , (SpaceO_1, benchIO "unfoldIterateMaybe__BinaryTree" $
          unfoldIterateMaybe__BinaryTree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterate_BinaryTree" $
          wideDfsUnfoldIterate_BinaryTree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterateRev_BinaryTree" $
          wideDfsUnfoldIterateRev_BinaryTree size)
    , (SpaceO_n, benchIO "bfsUnfoldIterateMaybe_BinaryTree" $
          bfsUnfoldIterateMaybe_BinaryTree size)
    , (SpaceO_n, benchIO "bfsUnfoldIterateRev_BinaryTree" $
          bfsUnfoldIterateRev_BinaryTree size)
    , (SpaceO_1, benchIO "foldUnfoldTreeWith_BinaryTree" $
          foldUnfoldTreeWith_BinaryTree size)
    , (SpaceO_1, benchIO "foldUnfoldTree_BinaryTree" $
          foldUnfoldTree_BinaryTree size)
    , (SpaceO_1, benchIO "refoldUnfoldTree_BinaryTree" $
          refoldUnfoldTree_BinaryTree size)
    , (SpaceO_1, benchIO "unfoldTreeEvents__BinaryTree" $
          unfoldTreeEvents__BinaryTree size)
    , (SpaceO_1, benchIO "unfoldIterateMaybe_Kary1000Tree" $
          unfoldIterateMaybe_Kary1000Tree size)
    , (SpaceO_1, benchIO "unfoldIterateMaybe__Kary1000Tree" $
          unfoldIterateMaybe__Kary1000Tree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterate_Kary1000Tree" $
          wideDfsUnfoldIterate_Kary1000Tree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterateRev_Kary1000Tree" $
          wideDfsUnfoldIterateRev_Kary1000Tree size)
    , (SpaceO_n, benchIO "bfsUnfoldIterateMaybe_Kary1000Tree" $
          bfsUnfoldIterateMaybe_Kary1000Tree size)
    , (SpaceO_n, benchIO "bfsUnfoldIterateRev_Kary1000Tree" $
          bfsUnfoldIterateRev_Kary1000Tree size)
    , (SpaceO_1, benchIO "foldUnfoldTreeWith_Kary1000Tree" $
          foldUnfoldTreeWith_Kary1000Tree size)
    , (SpaceO_1, benchIO "foldUnfoldTree_Kary1000Tree" $
          foldUnfoldTree_Kary1000Tree size)
    , (SpaceO_1, benchIO "refoldUnfoldTree_Kary1000Tree" $
          refoldUnfoldTree_Kary1000Tree size)
    , (SpaceO_1, benchIO "unfoldTreeEvents__Kary1000Tree" $
          unfoldTreeEvents__Kary1000Tree size)
    , (SpaceO_n, benchIO "unfoldIterateMaybe_LambdaTree" $
          unfoldIterateMaybe_LambdaTree size)
    , (SpaceO_1, benchIO "unfoldIterateMaybe__LambdaTree" $
          unfoldIterateMaybe__LambdaTree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterate_LambdaTree" $
          wideDfsUnfoldIterate_LambdaTree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterateRev_LambdaTree" $
          wideDfsUnfoldIterateRev_LambdaTree size)
    , (SpaceO_1, benchIO "bfsUnfoldIterateMaybe_LambdaTree" $
          bfsUnfoldIterateMaybe_LambdaTree size)
    , (SpaceO_1, benchIO "bfsUnfoldIterateRev_LambdaTree" $
          bfsUnfoldIterateRev_LambdaTree size)
    , (StackO_n, benchIO "foldUnfoldTreeWith_LambdaTree" $
          foldUnfoldTreeWith_LambdaTree size)
    , (StackO_n, benchIO "foldUnfoldTree_LambdaTree" $
          foldUnfoldTree_LambdaTree size)
    , (SpaceO_n, benchIO "refoldUnfoldTree_LambdaTree" $
          refoldUnfoldTree_LambdaTree size)
    , (SpaceO_n, benchIO "unfoldTreeEvents__LambdaTree" $
          unfoldTreeEvents__LambdaTree size)
    , (SpaceO_n, benchIO "unfoldIterateMaybe_CombTree" $
          unfoldIterateMaybe_CombTree size)
    , (SpaceO_n, benchIO "unfoldIterateMaybe__CombTree" $
          unfoldIterateMaybe__CombTree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterate_CombTree" $
          wideDfsUnfoldIterate_CombTree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterateRev_CombTree" $
          wideDfsUnfoldIterateRev_CombTree size)
    , (SpaceO_1, benchIO "bfsUnfoldIterateMaybe_CombTree" $
          bfsUnfoldIterateMaybe_CombTree size)
    , (SpaceO_1, benchIO "bfsUnfoldIterateRev_CombTree" $
          bfsUnfoldIterateRev_CombTree size)
    , (StackO_n, benchIO "foldUnfoldTreeWith_CombTree" $
          foldUnfoldTreeWith_CombTree size)
    , (StackO_n, benchIO "foldUnfoldTree_CombTree" $
          foldUnfoldTree_CombTree size)
    , (SpaceO_n, benchIO "refoldUnfoldTree_CombTree" $
          refoldUnfoldTree_CombTree size)
    , (SpaceO_n, benchIO "unfoldTreeEvents__CombTree" $
          unfoldTreeEvents__CombTree size)
    , (SpaceO_n, benchIO "unfoldIterateMaybe_Comb10Tree" $
          unfoldIterateMaybe_Comb10Tree size)
    , (SpaceO_n, benchIO "unfoldIterateMaybe__Comb10Tree" $
          unfoldIterateMaybe__Comb10Tree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterate_Comb10Tree" $
          wideDfsUnfoldIterate_Comb10Tree size)
    , (SpaceO_1, benchIO "wideDfsUnfoldIterateRev_Comb10Tree" $
          wideDfsUnfoldIterateRev_Comb10Tree size)
    , (SpaceO_1, benchIO "bfsUnfoldIterateMaybe_Comb10Tree" $
          bfsUnfoldIterateMaybe_Comb10Tree size)
    , (SpaceO_1, benchIO "bfsUnfoldIterateRev_Comb10Tree" $
          bfsUnfoldIterateRev_Comb10Tree size)
    , (StackO_n, benchIO "foldUnfoldTreeWith_Comb10Tree" $
          foldUnfoldTreeWith_Comb10Tree size)
    , (StackO_n, benchIO "foldUnfoldTree_Comb10Tree" $
          foldUnfoldTree_Comb10Tree size)
    , (SpaceO_n, benchIO "refoldUnfoldTree_Comb10Tree" $
          refoldUnfoldTree_Comb10Tree size)
    , (SpaceO_n, benchIO "unfoldTreeEvents__Comb10Tree" $
          unfoldTreeEvents__Comb10Tree size)
    ]
