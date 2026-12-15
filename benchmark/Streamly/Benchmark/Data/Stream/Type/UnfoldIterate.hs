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

import Data.Maybe (fromMaybe)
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
    , ("foldUnfoldTreeWith", Stream.foldUnfoldTreeWith seed unf sumNode 0)
    , ("foldUnfoldTree", Stream.foldUnfoldTree seed unf sumNodeFold 0)
    , ( "refoldUnfoldTree"
      , Stream.refoldUnfoldTree seed unf (Refold.foldl' (+)) 0
      )
    , ( "unfoldTreeEvents_"
      , Stream.fold
            (Fold.refoldTreeEvents (Refold.foldl' (+)) Fold.sum)
            $ Stream.unfoldTreeEvents_ seed unf (Stream.fromPure 0)
      )
    ]

    where

    -- The childRange of the lambda and comb trees has a separate case for
    -- the root. GHC can then build the state of the children unfold in both
    -- branches and pass it to a join point that it does not inline, which
    -- allocates the state for every node. Whether this happens depends on
    -- details of the surrounding code, not on the traversal: on the lambda
    -- tree foldUnfoldTreeWith allocated 12 MB and foldUnfoldTree 3.1 MB, and
    -- in a standalone program with childRange marked NOINLINE both
    -- allocated 3.3 MB.
    sumNode b results = (b +) <$> Stream.fold Fold.sum results
    sumNodeFold b = (b +) <$> Fold.sum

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

-- | The benchmarks of the traversals of a tree. The list gives the space
-- complexity of the traversals that do not use O(1) space on the tree.
{-# INLINE treeBenchmarks #-}
treeBenchmarks ::
    [(String, SpaceComplexity)] -> Tree -> [(SpaceComplexity, Benchmark)]
treeBenchmarks classes tree =
    [ (space name, benchIO ("iterate/" ++ treeName tree ++ "/" ++ name) io)
    | (name, io) <- traversals tree
    ]

    where

    space name = fromMaybe SpaceO_1 (lookup name classes)

-- The names use the same prefix as "Stream.Type.ConcatIterate" so that the
-- reports list the two families together. On the k-ary trees, the BFS
-- traversals hold a level of the tree in memory, and DFS holds memory
-- proportional to the depth. On the lambda tree, unfoldIterateMaybe holds
-- memory proportional to the depth and unfoldIterateMaybe_ constant memory.
-- On the combs, both DFS traversals hold memory proportional to the depth.
-- foldUnfoldTree and foldUnfoldTreeWith use stack proportional to the depth,
-- refoldUnfoldTree heap proportional to the depth.
-- unfoldTreeEvents_, folded bottom up with refoldTreeEvents to the same
-- result as foldUnfoldTreeWith, uses heap proportional to the depth.
--
-- size is matched strictly. The functions of the trees use size at every
-- node; a boxed size can be unboxed again at every node, inside the
-- traversal loop, which saves and restores the live variables of the loop
-- around the unboxing.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks !size =
       treeBenchmarks bfs (kary "binary" 2 size)
    ++ treeBenchmarks bfs (kary "1000-ary" 1000 size)
    ++ treeBenchmarks
        [ ("unfoldIterateMaybe", SpaceO_n)
        , ("foldUnfoldTreeWith", StackO_n)
        , ("foldUnfoldTree", StackO_n)
        , ("refoldUnfoldTree", SpaceO_n)
        , ("unfoldTreeEvents_", SpaceO_n)
        ]
        (lambda size)
    ++ treeBenchmarks combClasses (comb size)
    ++ treeBenchmarks combClasses (kcomb "comb-10" 10 16 size)

    where

    bfs =
        [ ("bfsUnfoldIterateMaybe", SpaceO_n)
        , ("bfsUnfoldIterateRev", SpaceO_n)
        ]

    combClasses =
        [ ("unfoldIterateMaybe", SpaceO_n)
        , ("unfoldIterateMaybe_", SpaceO_n)
        , ("foldUnfoldTreeWith", StackO_n)
        , ("foldUnfoldTree", StackO_n)
        , ("refoldUnfoldTree", SpaceO_n)
        , ("unfoldTreeEvents_", SpaceO_n)
        ]
