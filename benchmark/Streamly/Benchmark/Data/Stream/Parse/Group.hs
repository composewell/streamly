-- |
-- Module      : Stream.Parse
-- Copyright   : (c) 2018 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- {-# OPTIONS_GHC -fforce-recomp #-}

#ifdef __HADDOCK_VERSION__
#undef INSPECTION
#endif

#ifdef INSPECTION
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fplugin Test.Inspection.Plugin #-}
#endif

#ifdef INSPECTION
-- With GHC 9.14, an unexported binding can disappear from the core, and
-- then its inspect test cannot find it. So export every binding.
module Stream.Parse.Group where
#else
module Stream.Parse.Group (benchmarks) where
#endif

#ifdef INSPECTION
import GHC.Classes (IP)
import Test.Inspection
import GHC.Types (SPEC(..))
#endif

import Data.Bits (shiftR)
import Data.Monoid (Sum(..))

import Streamly.Internal.Data.Fold (Tuple'Fused)
import Streamly.Internal.Data.Stream (GroupByState)

import qualified Stream.Common as Common
import qualified Streamly.Internal.Data.Fold as FL
import qualified Streamly.Internal.Data.Stream as S

import Test.Tasty.Bench
import Streamly.Benchmark.Common
import Fusion.Plugin.Types
import Stream.Type (benchIO, withStream)

-------------------------------------------------------------------------------
-- Grouping transformations
-------------------------------------------------------------------------------

-- XXX use errorWithoutStackTrace to get rid of IP/srcLoc/CallStack
{-# ANN groupsWhile_LT (PermitPatternMatches [''Int,''GroupByState]) #-}
{-# ANN groupsWhile_LT (PermitConstructions
    [''Int,''GroupByState]) #-}
{-# NOINLINE groupsWhile_LT #-}
groupsWhile_LT :: Int -> Int -> IO ()
groupsWhile_LT value =
    withStream value $ Common.drain . S.groupsWhile (<) FL.drain

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'groupsWhile_LT [''IP]
-- XXX fails but can't find the type in the core printed
-- inspect $ 'groupsWhile_LT `hasNoType` ''S.Step
inspect $ 'groupsWhile_LT `hasNoType` ''FL.Step
inspect $ 'groupsWhile_LT `hasNoType` ''SPEC
#endif

{-# ANN groupsWhile_Eq (PermitPatternMatches [''Int,''GroupByState]) #-}
{-# ANN groupsWhile_Eq (PermitConstructions
    [''Int,''GroupByState]) #-}
{-# NOINLINE groupsWhile_Eq #-}
groupsWhile_Eq :: Int -> Int -> IO ()
groupsWhile_Eq value =
    withStream value $ Common.drain . S.groupsWhile (==) FL.drain

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'groupsWhile_Eq [''IP]
-- XXX fails but can't find the type in the core printed
-- inspect $ 'groupsWhile_Eq `hasNoType` ''S.Step
inspect $ 'groupsWhile_Eq `hasNoType` ''FL.Step
inspect $ 'groupsWhile_Eq `hasNoType` ''SPEC
#endif

{-# ANN groupsRollingBy_LT (PermitPatternMatches
    [''Int,''GroupByState,''S.Step]) #-}
{-# ANN groupsRollingBy_LT (PermitConstructions
    [''GroupByState,''Int,''S.Step]) #-}
{-# NOINLINE groupsRollingBy_LT #-}
groupsRollingBy_LT :: Int -> Int -> IO ()
groupsRollingBy_LT value =
    withStream value $ Common.drain . S.groupsRollingBy (<) FL.drain

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'groupsRollingBy_LT [''IP]
-- XXX GHC 9.14.1 does not remove Step here.
#if __GLASGOW_HASKELL__ < 914
inspect $ 'groupsRollingBy_LT `hasNoType` ''S.Step
#endif
-- inspect $ 'groupsRollingBy_LT `hasNoType` ''GroupByState
inspect $ 'groupsRollingBy_LT `hasNoType` ''FL.Step
inspect $ 'groupsRollingBy_LT `hasNoType` ''SPEC
#endif

-- A fold that does little work, in place of FL.drain. It uses every element
-- and every result, so GHC does not remove the code that computes them.
{-# INLINE sumInt #-}
sumInt :: Monad m => FL.Fold m Int Int
sumInt = FL.foldl' (+) 0

-- Groups of 16 equal elements.
{-# ANN groupsWhile_Eq16 (PermitPatternMatches
    [''Int,''GroupByState]) #-}
{-# ANN groupsWhile_Eq16 (PermitConstructions
    [''Int,''GroupByState]) #-}
{-# NOINLINE groupsWhile_Eq16 #-}
groupsWhile_Eq16 :: Int -> Int -> IO Int
groupsWhile_Eq16 value =
    withStream value
        $ S.fold sumInt . S.groupsWhile (==) sumInt . fmap (`shiftR` 4)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'groupsWhile_Eq16 [''IP]
inspect $ 'groupsWhile_Eq16 `hasNoType` ''FL.Step
#endif

{-# ANN groupsRollingBy_Eq (PermitPatternMatches
    [''Int,''GroupByState,''S.Step]) #-}
{-# ANN groupsRollingBy_Eq (PermitConstructions
    [''GroupByState,''Int,''S.Step]) #-}
{-# NOINLINE groupsRollingBy_Eq #-}
groupsRollingBy_Eq :: Int -> Int -> IO ()
groupsRollingBy_Eq value =
    withStream value $ Common.drain . S.groupsRollingBy (==) FL.drain

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'groupsRollingBy_Eq [''IP]
-- XXX GHC 9.14.1 does not remove Step here.
#if __GLASGOW_HASKELL__ < 914
inspect $ 'groupsRollingBy_Eq `hasNoType` ''S.Step
#endif
-- inspect $ 'groupsRollingBy_Eq `hasNoType` ''GroupByState
inspect $ 'groupsRollingBy_Eq `hasNoType` ''FL.Step
inspect $ 'groupsRollingBy_Eq `hasNoType` ''SPEC
#endif

{-# ANN foldIterateM (PermitPatternMatches [''Int,''Tuple'Fused]) #-}
{-# ANN foldIterateM (PermitConstructions [''Int,''Tuple'Fused]) #-}
{-# NOINLINE foldIterateM #-}
foldIterateM :: Int -> Int -> IO ()
foldIterateM value =
    withStream value $
        Common.drain
            . fmap getSum
            . S.foldIterateM
                (return . FL.take 2 . FL.sconcat) (return (Sum 0))
            . fmap Sum

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'foldIterateM [''IP]
inspect $ 'foldIterateM `hasNoType` ''S.Step
inspect $ 'foldIterateM `hasNoType` ''S.FIterState
inspect $ 'foldIterateM `hasNoType` ''FL.Step
inspect $ 'foldIterateM `hasNoType` ''SPEC
#endif

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

-- See "Naming benchmarks" in docs/Developer/Benchmarks.md.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size =
    -- Buffering operations using heap proportional to group/window sizes.
      [ (SpaceO_1, benchIO "groupsWhile_LT" $ groupsWhile_LT size)
      , (SpaceO_1, benchIO "groupsWhile_Eq" $ groupsWhile_Eq size)
      , (SpaceO_1, benchIO "groupsWhile_Eq16" $ groupsWhile_Eq16 size)
      , (SpaceO_1, benchIO "groupsRollingBy_LT" $ groupsRollingBy_LT size)
      , (SpaceO_1, benchIO "groupsRollingBy_Eq" $ groupsRollingBy_Eq size)

      , (SpaceO_1, benchIO "foldIterateM" $ foldIterateM size)
      ]
