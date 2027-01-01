-- |
-- Module      : Scanl.Container
-- Copyright   : (c) 2024 Composewell
--
-- License     : MIT
-- Maintainer  : streamly@composewell.com

{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- Benchmarks for operations exported from
-- Streamly.Internal.Data.Scanl.Container.
module Scanl.Container (benchmarks) where

import Data.IORef (IORef, newIORef, readIORef, modifyIORef)
import Data.Map.Strict (Map)
import Streamly.Internal.Data.Scanl (Scanl(..))
import System.IO.Unsafe (unsafePerformIO)

import qualified Data.Set as Set
import qualified Streamly.Internal.Data.Fold as FL
import qualified Streamly.Internal.Data.Scanl as Scanl
import qualified Streamly.Internal.Data.Stream as Stream

import Scanl.Type (benchIO, withStream, withPostscanl)
import Streamly.Benchmark.Common
import Test.Tasty.Bench

-------------------------------------------------------------------------------
-- Helpers
-------------------------------------------------------------------------------

{-# INLINE getKey #-}
getKey :: Int -> Int -> Int
getKey buckets = (`mod` buckets)

{-# INLINE limitedSum #-}
limitedSum :: Int -> Scanl IO Int Int
limitedSum n = Scanl.take n Scanl.sum

{-# NOINLINE ref #-}
ref :: IORef (Set.Set Int)
ref = unsafePerformIO $ newIORef Set.empty

{-# INLINE getScanl #-}
getScanl :: Int -> IO (Maybe (Scanl IO Int Int))
getScanl k = do
    set <- readIORef ref
    if Set.member k set
    then pure Nothing
    else do
        modifyIORef ref (Set.insert k)
        pure $ Just (limitedSum 100)

-------------------------------------------------------------------------------
-- Set operations
-------------------------------------------------------------------------------

{-# NOINLINE toSet #-}
toSet :: Int -> Int -> IO ()
toSet n = withPostscanl n Scanl.toSet

{-# NOINLINE toIntSet #-}
toIntSet :: Int -> Int -> IO ()
toIntSet n = withPostscanl n Scanl.toIntSet

{-# NOINLINE countDistinct #-}
countDistinct :: Int -> Int -> IO ()
countDistinct n = withPostscanl n Scanl.countDistinct

{-# NOINLINE countDistinctInt #-}
countDistinctInt :: Int -> Int -> IO ()
countDistinctInt n = withPostscanl n Scanl.countDistinctInt

{-# NOINLINE nub #-}
nub :: Int -> Int -> IO ()
nub n = withPostscanl n Scanl.nub

{-# NOINLINE nubInt #-}
nubInt :: Int -> Int -> IO ()
nubInt n = withPostscanl n Scanl.nubInt

-------------------------------------------------------------------------------
-- Demultiplexing
-------------------------------------------------------------------------------

{-# NOINLINE demuxIO_Sum100 #-}
demuxIO_Sum100 :: Int -> Int -> IO ()
demuxIO_Sum100 len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl (Scanl.demuxIO (getKey 64) getScanl)

{-# NOINLINE demuxIO_Sum #-}
demuxIO_Sum :: Int -> Int -> IO ()
demuxIO_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl
            (Scanl.demuxIO (getKey 64) (const (pure (Just Scanl.sum))))

{-# NOINLINE demux_Sum #-}
demux_Sum :: Int -> Int -> IO ()
demux_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl
            (Scanl.demux (getKey 64) (const (pure (Just Scanl.sum))))

{-# NOINLINE demuxGeneric_Sum #-}
demuxGeneric_Sum :: Int -> Int -> IO ()
demuxGeneric_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl
            (Scanl.demuxGeneric (getKey 64) (const (pure (Just Scanl.sum)))
                :: Scanl IO Int (IO (Map Int Int), Maybe (Int, Int)))

{-# NOINLINE demuxGenericIO_Sum #-}
demuxGenericIO_Sum :: Int -> Int -> IO ()
demuxGenericIO_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl
            (Scanl.demuxGenericIO (getKey 64) (const (pure (Just Scanl.sum)))
                :: Scanl IO Int (IO (Map Int Int), Maybe (Int, Int)))

-------------------------------------------------------------------------------
-- Classifying
-------------------------------------------------------------------------------

{-# NOINLINE classifyIO_Sum100 #-}
classifyIO_Sum100 :: Int -> Int -> IO ()
classifyIO_Sum100 len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl (Scanl.classifyIO (getKey 64) (limitedSum 100))

{-# NOINLINE classifyIO_Sum #-}
classifyIO_Sum :: Int -> Int -> IO ()
classifyIO_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl (Scanl.classifyIO (getKey 64) Scanl.sum)

{-# NOINLINE classify_Sum #-}
classify_Sum :: Int -> Int -> IO ()
classify_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl (Scanl.classify (getKey 64) Scanl.sum)

{-# NOINLINE classifyGeneric_Sum #-}
classifyGeneric_Sum :: Int -> Int -> IO ()
classifyGeneric_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl
            (Scanl.classifyGeneric (getKey 64) Scanl.sum
                :: Scanl IO Int (IO (Map Int Int), Maybe (Int, Int)))

{-# NOINLINE classifyGenericIO_Sum #-}
classifyGenericIO_Sum :: Int -> Int -> IO ()
classifyGenericIO_Sum len =
    withStream len $
        Stream.fold FL.drain
        . Stream.postscanl
            (Scanl.classifyGenericIO (getKey 64) Scanl.sum
                :: Scanl IO Int (IO (Map Int Int), Maybe (Int, Int)))

-------------------------------------------------------------------------------
-- Benchmarks
-------------------------------------------------------------------------------

-- See "Naming benchmarks" in docs/Developer/Benchmarks.md.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks value =
    fmap (SpaceO_1,)
        [ benchIO "demuxIO_Sum100 (64 buckets)" demuxIO_Sum100 value
        , benchIO "demuxIO_Sum (64 buckets)" demuxIO_Sum value
        , benchIO "classifyIO_Sum100 (64 buckets)" classifyIO_Sum100 value
        , benchIO "classifyIO_Sum (64 buckets)" classifyIO_Sum value
        ]
    ++ fmap (HeapO_n,)
        [ benchIO "toSet" toSet value
        , benchIO "toIntSet" toIntSet value
        , benchIO "countDistinct" countDistinct value
        , benchIO "countDistinctInt" countDistinctInt value
        , benchIO "nub" nub value
        , benchIO "nubInt" nubInt value
        , benchIO "demux_Sum (64 buckets)" demux_Sum value
        , benchIO "demuxGeneric_Sum (64 buckets)" demuxGeneric_Sum value
        , benchIO "demuxGenericIO_Sum (64 buckets)" demuxGenericIO_Sum value
        , benchIO "classify_Sum (64 buckets)" classify_Sum value
        , benchIO "classifyGeneric_Sum (64 buckets)" classifyGeneric_Sum value
        , benchIO "classifyGenericIO_Sum (64 buckets)" classifyGenericIO_Sum
            value
        ]
