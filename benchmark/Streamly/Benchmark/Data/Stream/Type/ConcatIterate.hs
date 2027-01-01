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

-- | Traverse the tree from the root 0 with the given combinator and sum the
-- nodes.
{-# INLINE runConcat #-}
runConcat ::
       (  (Int -> Maybe (Stream IO Int))
       -> Stream IO Int
       -> Stream IO Int
       )
    -> Tree
    -> IO Int
runConcat iter tree =
    Stream.fold Fold.sum $ iter children (Stream.fromPure 0)

    where

    -- The range is matched strictly: a lazy pair would be a thunk that the
    -- children stream evaluates again at every step.
    children n
        | hasChildren tree n =
            case childRange tree n of
                (!from, !to) -> Just (Stream.enumerateFromTo from to)
        | otherwise = Nothing

-- The actions are named <combinator>_<tree>. size is matched strictly. The
-- functions of the trees use size at every node; a boxed size can be unboxed
-- again at every node, inside the traversal loop, which saves and restores
-- the live variables of the loop around the unboxing.

{-# NOINLINE concatIterate_BinaryTree #-}
concatIterate_BinaryTree :: Int -> Int -> IO Int
concatIterate_BinaryTree !size _ =
    runConcat Stream.concatIterate (kary 2 size)

{-# NOINLINE concatIterate__BinaryTree #-}
concatIterate__BinaryTree :: Int -> Int -> IO Int
concatIterate__BinaryTree !size _ =
    runConcat Stream.concatIterate_ (kary 2 size)

{-# NOINLINE wideDfsConcatIterate_BinaryTree #-}
wideDfsConcatIterate_BinaryTree :: Int -> Int -> IO Int
wideDfsConcatIterate_BinaryTree !size _ =
    runConcat Stream.wideDfsConcatIterate (kary 2 size)

{-# NOINLINE wideDfsConcatIterateRev_BinaryTree #-}
wideDfsConcatIterateRev_BinaryTree :: Int -> Int -> IO Int
wideDfsConcatIterateRev_BinaryTree !size _ =
    runConcat Stream.wideDfsConcatIterateRev (kary 2 size)

{-# NOINLINE bfsConcatIterate_BinaryTree #-}
bfsConcatIterate_BinaryTree :: Int -> Int -> IO Int
bfsConcatIterate_BinaryTree !size _ =
    runConcat Stream.bfsConcatIterate (kary 2 size)

{-# NOINLINE bfsConcatIterateRev_BinaryTree #-}
bfsConcatIterateRev_BinaryTree :: Int -> Int -> IO Int
bfsConcatIterateRev_BinaryTree !size _ =
    runConcat Stream.bfsConcatIterateRev (kary 2 size)

{-# NOINLINE concatIterate_Kary1000Tree #-}
concatIterate_Kary1000Tree :: Int -> Int -> IO Int
concatIterate_Kary1000Tree !size _ =
    runConcat Stream.concatIterate (kary 1000 size)

{-# NOINLINE concatIterate__Kary1000Tree #-}
concatIterate__Kary1000Tree :: Int -> Int -> IO Int
concatIterate__Kary1000Tree !size _ =
    runConcat Stream.concatIterate_ (kary 1000 size)

{-# NOINLINE wideDfsConcatIterate_Kary1000Tree #-}
wideDfsConcatIterate_Kary1000Tree :: Int -> Int -> IO Int
wideDfsConcatIterate_Kary1000Tree !size _ =
    runConcat Stream.wideDfsConcatIterate (kary 1000 size)

{-# NOINLINE wideDfsConcatIterateRev_Kary1000Tree #-}
wideDfsConcatIterateRev_Kary1000Tree :: Int -> Int -> IO Int
wideDfsConcatIterateRev_Kary1000Tree !size _ =
    runConcat Stream.wideDfsConcatIterateRev (kary 1000 size)

{-# NOINLINE bfsConcatIterate_Kary1000Tree #-}
bfsConcatIterate_Kary1000Tree :: Int -> Int -> IO Int
bfsConcatIterate_Kary1000Tree !size _ =
    runConcat Stream.bfsConcatIterate (kary 1000 size)

{-# NOINLINE bfsConcatIterateRev_Kary1000Tree #-}
bfsConcatIterateRev_Kary1000Tree :: Int -> Int -> IO Int
bfsConcatIterateRev_Kary1000Tree !size _ =
    runConcat Stream.bfsConcatIterateRev (kary 1000 size)

{-# NOINLINE concatIterate_LambdaTree #-}
concatIterate_LambdaTree :: Int -> Int -> IO Int
concatIterate_LambdaTree !size _ =
    runConcat Stream.concatIterate (lambda size)

{-# NOINLINE concatIterate__LambdaTree #-}
concatIterate__LambdaTree :: Int -> Int -> IO Int
concatIterate__LambdaTree !size _ =
    runConcat Stream.concatIterate_ (lambda size)

{-# NOINLINE wideDfsConcatIterate_LambdaTree #-}
wideDfsConcatIterate_LambdaTree :: Int -> Int -> IO Int
wideDfsConcatIterate_LambdaTree !size _ =
    runConcat Stream.wideDfsConcatIterate (lambda size)

{-# NOINLINE wideDfsConcatIterateRev_LambdaTree #-}
wideDfsConcatIterateRev_LambdaTree :: Int -> Int -> IO Int
wideDfsConcatIterateRev_LambdaTree !size _ =
    runConcat Stream.wideDfsConcatIterateRev (lambda size)

{-# NOINLINE bfsConcatIterate_LambdaTree #-}
bfsConcatIterate_LambdaTree :: Int -> Int -> IO Int
bfsConcatIterate_LambdaTree !size _ =
    runConcat Stream.bfsConcatIterate (lambda size)

{-# NOINLINE bfsConcatIterateRev_LambdaTree #-}
bfsConcatIterateRev_LambdaTree :: Int -> Int -> IO Int
bfsConcatIterateRev_LambdaTree !size _ =
    runConcat Stream.bfsConcatIterateRev (lambda size)

{-# NOINLINE concatIterate_CombTree #-}
concatIterate_CombTree :: Int -> Int -> IO Int
concatIterate_CombTree !size _ =
    runConcat Stream.concatIterate (comb size)

{-# NOINLINE concatIterate__CombTree #-}
concatIterate__CombTree :: Int -> Int -> IO Int
concatIterate__CombTree !size _ =
    runConcat Stream.concatIterate_ (comb size)

{-# NOINLINE wideDfsConcatIterate_CombTree #-}
wideDfsConcatIterate_CombTree :: Int -> Int -> IO Int
wideDfsConcatIterate_CombTree !size _ =
    runConcat Stream.wideDfsConcatIterate (comb size)

{-# NOINLINE wideDfsConcatIterateRev_CombTree #-}
wideDfsConcatIterateRev_CombTree :: Int -> Int -> IO Int
wideDfsConcatIterateRev_CombTree !size _ =
    runConcat Stream.wideDfsConcatIterateRev (comb size)

{-# NOINLINE bfsConcatIterate_CombTree #-}
bfsConcatIterate_CombTree :: Int -> Int -> IO Int
bfsConcatIterate_CombTree !size _ =
    runConcat Stream.bfsConcatIterate (comb size)

{-# NOINLINE bfsConcatIterateRev_CombTree #-}
bfsConcatIterateRev_CombTree :: Int -> Int -> IO Int
bfsConcatIterateRev_CombTree !size _ =
    runConcat Stream.bfsConcatIterateRev (comb size)

{-# NOINLINE concatIterate_Comb10Tree #-}
concatIterate_Comb10Tree :: Int -> Int -> IO Int
concatIterate_Comb10Tree !size _ =
    runConcat Stream.concatIterate (kcomb 10 16 size)

{-# NOINLINE concatIterate__Comb10Tree #-}
concatIterate__Comb10Tree :: Int -> Int -> IO Int
concatIterate__Comb10Tree !size _ =
    runConcat Stream.concatIterate_ (kcomb 10 16 size)

{-# NOINLINE wideDfsConcatIterate_Comb10Tree #-}
wideDfsConcatIterate_Comb10Tree :: Int -> Int -> IO Int
wideDfsConcatIterate_Comb10Tree !size _ =
    runConcat Stream.wideDfsConcatIterate (kcomb 10 16 size)

{-# NOINLINE wideDfsConcatIterateRev_Comb10Tree #-}
wideDfsConcatIterateRev_Comb10Tree :: Int -> Int -> IO Int
wideDfsConcatIterateRev_Comb10Tree !size _ =
    runConcat Stream.wideDfsConcatIterateRev (kcomb 10 16 size)

{-# NOINLINE bfsConcatIterate_Comb10Tree #-}
bfsConcatIterate_Comb10Tree :: Int -> Int -> IO Int
bfsConcatIterate_Comb10Tree !size _ =
    runConcat Stream.bfsConcatIterate (kcomb 10 16 size)

{-# NOINLINE bfsConcatIterateRev_Comb10Tree #-}
bfsConcatIterateRev_Comb10Tree :: Int -> Int -> IO Int
bfsConcatIterateRev_Comb10Tree !size _ =
    runConcat Stream.bfsConcatIterateRev (kcomb 10 16 size)

-------------------------------------------------------------------------------
-- Benchmarks
-------------------------------------------------------------------------------

-- On the k-ary trees, the BFS traversals hold a level of the tree in memory,
-- and DFS holds memory proportional to the depth. On the lambda tree,
-- concatIterate holds memory proportional to the depth and concatIterate_
-- constant memory. On the combs, both DFS traversals hold memory proportional
-- to the depth.
--
-- See "Naming benchmarks" in docs/Developer/Benchmarks.md.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size =
    [ (SpaceO_1, benchIO "concatIterate_BinaryTree" $
          concatIterate_BinaryTree size)
    , (SpaceO_1, benchIO "concatIterate__BinaryTree" $
          concatIterate__BinaryTree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterate_BinaryTree" $
          wideDfsConcatIterate_BinaryTree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterateRev_BinaryTree" $
          wideDfsConcatIterateRev_BinaryTree size)
    , (SpaceO_n, benchIO "bfsConcatIterate_BinaryTree" $
          bfsConcatIterate_BinaryTree size)
    , (SpaceO_n, benchIO "bfsConcatIterateRev_BinaryTree" $
          bfsConcatIterateRev_BinaryTree size)
    , (SpaceO_1, benchIO "concatIterate_Kary1000Tree" $
          concatIterate_Kary1000Tree size)
    , (SpaceO_1, benchIO "concatIterate__Kary1000Tree" $
          concatIterate__Kary1000Tree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterate_Kary1000Tree" $
          wideDfsConcatIterate_Kary1000Tree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterateRev_Kary1000Tree" $
          wideDfsConcatIterateRev_Kary1000Tree size)
    , (SpaceO_n, benchIO "bfsConcatIterate_Kary1000Tree" $
          bfsConcatIterate_Kary1000Tree size)
    , (SpaceO_n, benchIO "bfsConcatIterateRev_Kary1000Tree" $
          bfsConcatIterateRev_Kary1000Tree size)
    , (SpaceO_n, benchIO "concatIterate_LambdaTree" $
          concatIterate_LambdaTree size)
    , (SpaceO_1, benchIO "concatIterate__LambdaTree" $
          concatIterate__LambdaTree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterate_LambdaTree" $
          wideDfsConcatIterate_LambdaTree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterateRev_LambdaTree" $
          wideDfsConcatIterateRev_LambdaTree size)
    , (SpaceO_1, benchIO "bfsConcatIterate_LambdaTree" $
          bfsConcatIterate_LambdaTree size)
    , (SpaceO_1, benchIO "bfsConcatIterateRev_LambdaTree" $
          bfsConcatIterateRev_LambdaTree size)
    , (SpaceO_n, benchIO "concatIterate_CombTree" $
          concatIterate_CombTree size)
    , (SpaceO_n, benchIO "concatIterate__CombTree" $
          concatIterate__CombTree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterate_CombTree" $
          wideDfsConcatIterate_CombTree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterateRev_CombTree" $
          wideDfsConcatIterateRev_CombTree size)
    , (SpaceO_1, benchIO "bfsConcatIterate_CombTree" $
          bfsConcatIterate_CombTree size)
    , (SpaceO_1, benchIO "bfsConcatIterateRev_CombTree" $
          bfsConcatIterateRev_CombTree size)
    , (SpaceO_n, benchIO "concatIterate_Comb10Tree" $
          concatIterate_Comb10Tree size)
    , (SpaceO_n, benchIO "concatIterate__Comb10Tree" $
          concatIterate__Comb10Tree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterate_Comb10Tree" $
          wideDfsConcatIterate_Comb10Tree size)
    , (SpaceO_1, benchIO "wideDfsConcatIterateRev_Comb10Tree" $
          wideDfsConcatIterateRev_Comb10Tree size)
    , (SpaceO_1, benchIO "bfsConcatIterate_Comb10Tree" $
          bfsConcatIterate_Comb10Tree size)
    , (SpaceO_1, benchIO "bfsConcatIterateRev_Comb10Tree" $
          bfsConcatIterateRev_Comb10Tree size)
    ]
