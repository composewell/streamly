-- |
-- Module      : Stream.Eliminate
-- Copyright   : (c) 2018 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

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
module Stream.Eliminate where
#else
module Stream.Eliminate (benchmarks) where
#endif

import Control.Monad ((>=>), when)
import Data.Functor.Identity (Identity(..), runIdentity)
import Data.Maybe (isJust)
import GHC.Types (SPEC(..))

import qualified Streamly.Internal.Data.Fold as Fold

#ifdef INSPECTION
import GHC.Classes (IP)
import Test.Inspection
#endif

import Stream.Common hiding (benchIO)
import Stream.Type (benchIO, withStream, withPureStream)
import Streamly.Internal.Data.Stream (Stream, Step)
import qualified Streamly.Internal.Data.Stream as S

import Test.Tasty.Bench
import Streamly.Benchmark.Common
import Fusion.Plugin.Types
import Prelude hiding (length, sum, or, and, any, all, notElem, elem, (!!),
    lookup, repeat, minimum, maximum, product, last, mapM_, init, tail)
import qualified Prelude

-------------------------------------------------------------------------------
-- Stream folds
-------------------------------------------------------------------------------

-------------------------------------------------------------------------------
-- Reductions
-------------------------------------------------------------------------------

{-# ANN init CheckFusion #-}
{-# NOINLINE init #-}
init :: Int -> Int -> IO ()
init value = withStream value (S.init >=> Prelude.mapM_ S.drain)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'init [''IP]
inspect $ 'init `hasNoType` ''S.Step
inspect $ 'init `hasNoType` ''Fold.Step
inspect $ 'init `hasNoType` ''SPEC
#endif

{-# ANN mapM_ CheckFusion #-}
{-# NOINLINE mapM_ #-}
mapM_ :: Int -> Int -> IO ()
mapM_ value = withStream value (S.mapM_ (\_ -> return ()))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'mapM_ [''IP]
inspect $ 'mapM_ `hasNoType` ''S.Step
inspect $ 'mapM_ `hasNoType` ''Fold.Step
inspect $ 'mapM_ `hasNoType` ''SPEC
#endif

{-# ANN last CheckFusion #-}
{-# NOINLINE last #-}
last :: Int -> Int -> IO (Maybe Int)
last value = withStream value S.last

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'last [''IP]
inspect $ 'last `hasNoType` ''S.Step
inspect $ 'last `hasNoType` ''Fold.Step
inspect $ 'last `hasNoType` ''SPEC
#endif

{-# ANN foldl1' CheckFusion #-}
{-# NOINLINE foldl1' #-}
foldl1' :: Int -> Int -> IO (Maybe Int)
foldl1' value = withStream value (S.fold (Fold.foldl1' (+)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'foldl1' [''IP]
inspect $ 'foldl1' `hasNoType` ''S.Step
#endif

-- NOTE: eta expansion is required to eliminate the pattern match on S.Step
-- type. Step is included to avoid accidental eta reduction.
{-# ANN foldl1'_Identity CheckFusion #-}
{-# NOINLINE foldl1'_Identity #-}
foldl1'_Identity :: Int -> Int -> IO (Maybe Int)
foldl1'_Identity value n =
    withPureStream value (runIdentity . S.fold (Fold.foldl1' (+))) n

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'foldl1'_Identity [''IP]
inspect $ 'foldl1'_Identity `hasNoType` ''S.Step
#endif

{-# ANN elem CheckFusion #-}
{-# NOINLINE elem #-}
elem :: Int -> Int -> IO Bool
elem value = withStream value (S.elem (value + 1))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'elem [''IP]
inspect $ 'elem `hasNoType` ''S.Step
inspect $ 'elem `hasNoType` ''Fold.Step
inspect $ 'elem `hasNoType` ''SPEC
#endif

{-# ANN notElem CheckFusion #-}
{-# NOINLINE notElem #-}
notElem :: Int -> Int -> IO Bool
notElem value = withStream value (S.notElem (value + 1))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'notElem [''IP]
inspect $ 'notElem `hasNoType` ''S.Step
inspect $ 'notElem `hasNoType` ''Fold.Step
inspect $ 'notElem `hasNoType` ''SPEC
#endif

{-# ANN length CheckFusion #-}
{-# NOINLINE length #-}
length :: Int -> Int -> IO Int
length value = withStream value (S.fold Fold.length)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'length [''IP]
inspect $ 'length `hasNoType` ''S.Step
inspect $ 'length `hasNoType` ''Fold.Step
inspect $ 'length `hasNoType` ''SPEC
#endif

{-# ANN all CheckFusion #-}
{-# NOINLINE all #-}
all :: Int -> Int -> IO Bool
all value = withStream value (S.all (<= (value + 1)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'all [''IP]
inspect $ 'all `hasNoType` ''S.Step
inspect $ 'all `hasNoType` ''Fold.Step
inspect $ 'all `hasNoType` ''SPEC
#endif

{-# ANN any CheckFusion #-}
{-# NOINLINE any #-}
any :: Int -> Int -> IO Bool
any value = withStream value (S.any (> (value + 1)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'any [''IP]
inspect $ 'any `hasNoType` ''S.Step
inspect $ 'any `hasNoType` ''Fold.Step
inspect $ 'any `hasNoType` ''SPEC
#endif

{-# ANN and CheckFusion #-}
{-# NOINLINE and #-}
and :: Int -> Int -> IO Bool
and value = withStream value (S.fold Fold.and . S.map (<= (value + 1)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'and [''IP]
inspect $ 'and `hasNoType` ''S.Step
inspect $ 'and `hasNoType` ''Fold.Step
inspect $ 'and `hasNoType` ''SPEC
#endif

{-# ANN or CheckFusion #-}
{-# NOINLINE or #-}
or :: Int -> Int -> IO Bool
or value = withStream value (S.fold Fold.or . S.map (> (value + 1)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'or [''IP]
inspect $ 'or `hasNoType` ''S.Step
inspect $ 'or `hasNoType` ''Fold.Step
inspect $ 'or `hasNoType` ''SPEC
#endif

{-# ANN find CheckFusion #-}
{-# NOINLINE find #-}
find :: Int -> Int -> IO (Maybe Int)
find value = withStream value (S.find (== (value + 1)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'find [''IP]
inspect $ 'find `hasNoType` ''S.Step
inspect $ 'find `hasNoType` ''Fold.Step
inspect $ 'find `hasNoType` ''SPEC
#endif

{-# ANN findM CheckFusion #-}
{-# NOINLINE findM #-}
findM :: Int -> Int -> IO (Maybe Int)
findM value = withStream value (S.findM (\z -> return $ z == (value + 1)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'findM [''IP]
inspect $ 'findM `hasNoType` ''S.Step
inspect $ 'findM `hasNoType` ''Fold.Step
inspect $ 'findM `hasNoType` ''SPEC
#endif

{-# ANN maximum CheckFusion #-}
{-# NOINLINE maximum #-}
maximum :: Int -> Int -> IO (Maybe Int)
maximum value = withStream value S.maximum

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'maximum [''IP]
inspect $ 'maximum `hasNoType` ''S.Step
inspect $ 'maximum `hasNoType` ''Fold.Step
inspect $ 'maximum `hasNoType` ''SPEC
#endif

{-# ANN minimum CheckFusion #-}
{-# NOINLINE minimum #-}
minimum :: Int -> Int -> IO (Maybe Int)
minimum value = withStream value S.minimum

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'minimum [''IP]
inspect $ 'minimum `hasNoType` ''S.Step
inspect $ 'minimum `hasNoType` ''Fold.Step
inspect $ 'minimum `hasNoType` ''SPEC
#endif

{-# ANN sum CheckFusion #-}
{-# NOINLINE sum #-}
sum :: Int -> Int -> IO Int
sum value = withStream value (S.fold Fold.sum)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'sum [''IP]
inspect $ 'sum `hasNoType` ''S.Step
inspect $ 'sum `hasNoType` ''Fold.Step
inspect $ 'sum `hasNoType` ''SPEC
#endif

{-# ANN product CheckFusion #-}
{-# NOINLINE product #-}
product :: Int -> Int -> IO Int
product value = withStream value (S.fold Fold.product)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'product [''IP]
inspect $ 'product `hasNoType` ''S.Step
inspect $ 'product `hasNoType` ''Fold.Step
inspect $ 'product `hasNoType` ''SPEC
#endif

{-# ANN minimumBy CheckFusion #-}
{-# NOINLINE minimumBy #-}
minimumBy :: Int -> Int -> IO (Maybe Int)
minimumBy value = withStream value (S.minimumBy compare)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'minimumBy [''IP]
inspect $ 'minimumBy `hasNoType` ''S.Step
inspect $ 'minimumBy `hasNoType` ''Fold.Step
inspect $ 'minimumBy `hasNoType` ''SPEC
#endif

{-# ANN maximumBy CheckFusion #-}
{-# NOINLINE maximumBy #-}
maximumBy :: Int -> Int -> IO (Maybe Int)
maximumBy value = withStream value (S.maximumBy compare)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'maximumBy [''IP]
inspect $ 'maximumBy `hasNoType` ''S.Step
inspect $ 'maximumBy `hasNoType` ''Fold.Step
inspect $ 'maximumBy `hasNoType` ''SPEC
#endif

{-# ANN the CheckFusion #-}
{-# NOINLINE the #-}
the :: Int -> Int -> IO (Maybe Int)
the value = S.the . repeat value

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'the [''IP]
inspect $ 'the `hasNoType` ''S.Step
inspect $ 'the `hasNoType` ''Fold.Step
inspect $ 'the `hasNoType` ''SPEC
#endif

{-# ANN indexOp CheckFusion #-}
{-# NOINLINE indexOp #-}
indexOp :: Int -> Int -> IO (Maybe Int)
indexOp value = withStream value (S.!! value)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'indexOp [''IP]
inspect $ 'indexOp `hasNoType` ''S.Step
inspect $ 'indexOp `hasNoType` ''Fold.Step
inspect $ 'indexOp `hasNoType` ''SPEC
#endif

{-# ANN lookupNever CheckFusion #-}
{-# NOINLINE lookupNever #-}
lookupNever :: Int -> Int -> IO (Maybe Int)
lookupNever value =
    withStream value (S.lookup (value + 1) . S.map (\x -> (x, x)))

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'lookupNever [''IP]
inspect $ 'lookupNever `hasNoType` ''S.Step
inspect $ 'lookupNever `hasNoType` ''Fold.Step
inspect $ 'lookupNever `hasNoType` ''SPEC
#endif

{-# ANN toListRev (PermitPatternMatches [''SPEC, ''[], ''Int]) #-}
{-# ANN toListRev (PermitConstructions [''Int,''[]]) #-}
{-# NOINLINE toListRev #-}
toListRev :: Int -> Int -> IO [Int]
toListRev value = withStream value S.toListRev

-- NOTE: this is a Fold benchmark, used here only for comparison with toListRev
{-# ANN toStreamRev (PermitPatternMatches [''SPEC, ''[], ''Int]) #-}
{-# ANN toStreamRev (PermitConstructions
    [''Int,''[],''Step]) #-}
{-# NOINLINE toStreamRev #-}
toStreamRev :: Int -> Int -> IO (Stream Identity Int)
toStreamRev value = withStream value (S.fold Fold.toStreamRev)

-- NOTE: this is a Fold benchmark, used here only for comparison with ToList
{-# ANN toStream (PermitPatternMatches [''[]]) #-}
{-# ANN toStream (PermitConstructions [''Int,''[],''Step]) #-}
{-# NOINLINE toStream #-}
toStream :: Int -> Int -> IO (Stream Identity Int)
toStream value = withStream value (S.fold Fold.toStream)

-------------------------------------------------------------------------------
-- Multi-stream folds
-------------------------------------------------------------------------------

{-# ANN isPrefixOf CheckFusion #-}
{-# NOINLINE isPrefixOf #-}
isPrefixOf :: Int -> Int -> IO Bool
isPrefixOf value = withStream value (\src -> S.isPrefixOf src src)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'isPrefixOf [''IP]
inspect $ 'isPrefixOf `hasNoType` ''S.Step
inspect $ 'isPrefixOf `hasNoType` ''Fold.Step
inspect $ 'isPrefixOf `hasNoType` ''SPEC
#endif

{-# ANN isSubsequenceOf CheckFusion #-}
{-# NOINLINE isSubsequenceOf #-}
isSubsequenceOf :: Int -> Int -> IO Bool
isSubsequenceOf value = withStream value (\src -> S.isSubsequenceOf src src)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'isSubsequenceOf [''IP]
inspect $ 'isSubsequenceOf `hasNoType` ''S.Step
inspect $ 'isSubsequenceOf `hasNoType` ''Fold.Step
inspect $ 'isSubsequenceOf `hasNoType` ''SPEC
#endif

{-# ANN stripPrefix CheckFusion #-}
{-# NOINLINE stripPrefix #-}
stripPrefix :: Int -> Int -> IO ()
stripPrefix value = withStream value (\src -> do
    _ <- S.stripPrefix src src
    return ())

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'stripPrefix [''IP]
inspect $ 'stripPrefix `hasNoType` ''S.Step
inspect $ 'stripPrefix `hasNoType` ''Fold.Step
inspect $ 'stripPrefix `hasNoType` ''SPEC
#endif

-------------------------------------------------------------------------------
-- Iterating using tail
-------------------------------------------------------------------------------

{-# ANN tail_Iterated (PermitPatternMatches [''Int,''Step]) #-}
{-# ANN tail_Iterated (PermitConstructions [''Int,''Step]) #-}
{-# NOINLINE tail_Iterated #-}
tail_Iterated :: Int -> Int -> IO ()
tail_Iterated value = withStream value go
    where go s = S.tail s >>= Prelude.mapM_ go

{-# ANN tail_Null_Head_Iterated (PermitPatternMatches [''Int,''Step]) #-}
{-# ANN tail_Null_Head_Iterated (PermitConstructions
    [''Int,''Step]) #-}
{-# NOINLINE tail_Null_Head_Iterated #-}
tail_Null_Head_Iterated :: Int -> Int -> IO ()
tail_Null_Head_Iterated value = withStream value go
    where
    go s = do
        r <- S.null s
        when (not r) $ do
            _ <- S.head s
            S.tail s >>= Prelude.mapM_ go

{-# ANN tail_Null_Iterated (PermitPatternMatches [''Int,''Step]) #-}
{-# ANN tail_Null_Iterated (PermitConstructions
    [''Int,''Step]) #-}
{-# NOINLINE tail_Null_Iterated #-}
tail_Null_Iterated :: Int -> Int -> IO ()
tail_Null_Iterated value = withStream value go
    where
    go s = do
        r <- S.null s
        when (not r) $ S.tail s >>= Prelude.mapM_ go

{-# ANN tail_Head_Iterated (PermitPatternMatches [''Int,''Step]) #-}
{-# ANN tail_Head_Iterated (PermitConstructions
    [''Int,''Step]) #-}
{-# NOINLINE tail_Head_Iterated #-}
tail_Head_Iterated :: Int -> Int -> IO ()
tail_Head_Iterated value = withStream value go
    where
    go s = do
        h <- S.head s
        when (isJust h) $ S.tail s >>= Prelude.mapM_ go

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

-- In addition to gauge options, the number of elements in the stream can be
-- passed using the --stream-size option.
--
-- See "Naming benchmarks" in docs/Developer/Benchmarks.md.
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size =
    -- Basic folds
      [ (SpaceO_1, benchIO "foldl1'" $ foldl1' size)
      , (SpaceO_1, benchIO "foldl1'_Identity" $ foldl1'_Identity size)

      -- deconstruction
      , (SpaceO_1, benchIO "mapM_" $ mapM_ size)
      , (SpaceO_1, benchIO "last" $ last size)
      , (SpaceO_1, benchIO "init" $ init size)

      -- this is too fast, causes all benchmarks reported in ns
    -- , benchIO "head" $ ...
      , (SpaceO_1, benchIO "length" $ length size)
      , (SpaceO_1, benchIO "sum" $ sum size)
      , (SpaceO_1, benchIO "product" $ product size)
      , (SpaceO_1, benchIO "maximumBy" $ maximumBy size)
      , (SpaceO_1, benchIO "maximum" $ maximum size)
      , (SpaceO_1, benchIO "minimumBy" $ minimumBy size)
      , (SpaceO_1, benchIO "minimum" $ minimum size)

      , (SpaceO_1, benchIO "the" $ the size)
      , (SpaceO_1, benchIO "find" $ find size)
      , (SpaceO_1, benchIO "findM" $ findM size)
      -- , benchIO "lookupFirst" $ ...
      , (SpaceO_1, benchIO "lookupNever" $ lookupNever size)
      , (SpaceO_1, benchIO "(!!)" $ indexOp size)
      , (SpaceO_1, benchIO "elem" $ elem size)
      , (SpaceO_1, benchIO "notElem" $ notElem size)
      , (SpaceO_1, benchIO "all" $ all size)
      , (SpaceO_1, benchIO "any" $ any size)
      , (SpaceO_1, benchIO "and" $ and size)
      , (SpaceO_1, benchIO "or" $ or size)

      , (SpaceO_1, benchIO "isPrefixOf" $ isPrefixOf size)
      , (SpaceO_1, benchIO "isSubsequenceOf" $ isSubsequenceOf size)
      , (SpaceO_1, benchIO "stripPrefix" $ stripPrefix size)

      -- Converting the stream to a list or pure stream in a strict monad
      , (HeapO_n, benchIO "toListRev" $ toListRev size)
      , (HeapO_n, benchIO "toStreamRev" $ toStreamRev size)

      -- Converting the stream to a list or pure stream in a strict monad
      , (SpaceO_n, benchIO "toStream" $ toStream size)

      , (StackO_n, benchIO "tail_Iterated" $ tail_Iterated size)
      , (StackO_n, benchIO "tail_Null_Iterated" $ tail_Null_Iterated size)
      , (StackO_n, benchIO "tail_Head_Iterated" $ tail_Head_Iterated size)
      , (StackO_n, benchIO "tail_Null_Head_Iterated" $
            tail_Null_Head_Iterated size)
      ]
