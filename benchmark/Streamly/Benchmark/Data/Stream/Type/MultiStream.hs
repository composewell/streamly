-- |
-- Module      : Stream.Type.MultiStream
-- Copyright   : (c) 2018 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RankNTypes #-}

#ifdef __HADDOCK_VERSION__
#undef INSPECTION
#endif

#ifdef INSPECTION
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fplugin Test.Inspection.Plugin #-}
#endif

-- | Benchmarks for operations combining multiple streams: appending, zipping,
-- @concatMap@\/@unfoldEach@ style flattening and the @foldMany@ family.
module Stream.Type.MultiStream
    ( benchmarks
    ) where

#ifdef INSPECTION
import GHC.Types (SPEC(..))
import Test.Inspection
import qualified Streamly.Internal.Data.Fold as Fold
import qualified Streamly.Internal.Data.Producer as Producer
#endif

import Data.Monoid (Sum(..))
import Streamly.Internal.Data.Stream (Stream)
import Streamly.Data.Unfold (Unfold)

import qualified Streamly.Internal.Data.Fold as FL
import qualified Streamly.Internal.Data.Refold.Type as Refold
import qualified Streamly.Internal.Data.Stream as S
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Unfold as UF

import Test.Tasty.Bench
import qualified Stream.Common as Common
import Stream.Common hiding (benchIO)
import Stream.Type.Basic (benchIO, withRandomIntIO, withStream)
import Streamly.Benchmark.Common
import Prelude hiding (concatMap, zipWith)

-------------------------------------------------------------------------------
-- Multi-stream
-------------------------------------------------------------------------------

-------------------------------------------------------------------------------
-- Appending
-------------------------------------------------------------------------------

{-# NOINLINE serial2 #-}
serial2 :: Int -> IO ()
serial2 count = withRandomIntIO $ \n ->
    drain $
        Common.append
            (sourceUnfoldrM count n)
            (sourceUnfoldrM count (n + 1))

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'serial2
inspect $ 'serial2 `hasNoType` ''SPEC
inspect $ 'serial2 `hasNoType` ''S.AppendState
inspect $ 'serial2 `hasNoType` ''S.Step
inspect $ 'serial2 `hasNoType` ''Fold.Step
#endif

{-# NOINLINE serial4 #-}
serial4 :: Int -> IO ()
serial4 count = withRandomIntIO $ \n ->
    drain $
    Common.append
        (Common.append
            (sourceUnfoldrM count n)
            (sourceUnfoldrM count (n + 1)))
        (Common.append
              (sourceUnfoldrM count (n + 2))
              (sourceUnfoldrM count (n + 3)))

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'serial4
inspect $ 'serial4 `hasNoType` ''SPEC
inspect $ 'serial4 `hasNoType` ''S.AppendState
inspect $ 'serial4 `hasNoType` ''S.Step
inspect $ 'serial4 `hasNoType` ''Fold.Step
#endif

-------------------------------------------------------------------------------
-- Branching
-------------------------------------------------------------------------------

ifThenElse2 :: Int -> IO ()
ifThenElse2 count = withRandomIntIO $ \n ->
    drain $
        S.ifThenElse
            (return True)
            (sourceUnfoldrM count n)
            (sourceUnfoldrM count (n + 1))

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'ifThenElse2
inspect $ 'ifThenElse2 `hasNoType` ''SPEC
inspect $ 'ifThenElse2 `hasNoType` ''S.IfThenElseState
inspect $ 'ifThenElse2 `hasNoType` ''S.Step
inspect $ 'ifThenElse2 `hasNoType` ''Fold.Step
#endif

-------------------------------------------------------------------------------
-- Zipping
-------------------------------------------------------------------------------

{-# NOINLINE zipWith #-}
zipWith :: Int -> IO ()
zipWith value = withRandomIntIO $ \n ->
    let src = sourceUnfoldrM value n
    in drain $ S.zipWith (,) src src

#ifdef INSPECTION
inspect $ 'zipWith `hasNoType` ''SPEC
-- inspect $ 'zipWith `hasNoType` ''S.Step
inspect $ 'zipWith `hasNoType` ''Fold.Step
#endif

{-# NOINLINE zipWithM #-}
zipWithM :: Int -> IO ()
zipWithM value = withRandomIntIO $ \n ->
    let src = sourceUnfoldrM value n
    in drain $ S.zipWithM (curry return) src src

#ifdef INSPECTION
inspect $ 'zipWithM `hasNoType` ''SPEC
-- inspect $ 'zipWithM `hasNoType` ''S.Step
inspect $ 'zipWithM `hasNoType` ''Fold.Step
#endif

-------------------------------------------------------------------------------
-- Concat
-------------------------------------------------------------------------------

{-# INLINE sourceConcatMapSingletonStreams #-}
sourceConcatMapSingletonStreams :: Monad m => Int -> Int -> Stream m (Stream m Int)
sourceConcatMapSingletonStreams count start =
    fmap Stream.fromPure $ sourceUnfoldr count start

{-# INLINE sourceConcatMapStreams #-}
sourceConcatMapStreams :: Monad m => Int -> Int -> Int -> Stream m (Stream m Int)
sourceConcatMapStreams outer inner start =
    fmap (sourceUnfoldr inner) $ sourceUnfoldr outer start

{-# NOINLINE concatMap #-}
concatMap :: Int -> Int -> IO ()
concatMap outer inner = withRandomIntIO $ \n ->
    drain $ S.concatMap
        (sourceUnfoldrM inner)
        (sourceUnfoldrM outer n)

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'concatMap
inspect $ 'concatMap `hasNoType` ''SPEC
-- inspect $ 'concatMap `hasNoType` ''S.Step
inspect $ 'concatMap `hasNoType` ''Fold.Step
#endif

{-# NOINLINE concatMapM2 #-}
concatMapM2 :: Int -> IO ()
concatMapM2 value = withStream value $ \s ->
    drain $ do
        Stream.concatMapM (\x ->
            pure $ Stream.concatMapM (\y ->
                pure $ Stream.fromPure $ x + y) s) s

{-# NOINLINE concatMapM3 #-}
concatMapM3 :: Int -> IO ()
concatMapM3 value = withStream value $ \s ->
    drain $ do
        Stream.concatMapM (\x ->
            pure $ Stream.concatMapM (\y ->
                pure $ Stream.concatMapM (\z ->
                    pure $ Stream.fromPure $ x + y + z) s) s) s

{-# NOINLINE concatMapViaUnfoldEach #-}
concatMapViaUnfoldEach :: Int -> Int -> IO ()
concatMapViaUnfoldEach outer inner = withRandomIntIO $ \n ->
    drain $ cmap
        (sourceUnfoldrM inner)
        (sourceUnfoldrM outer n)

    where

    cmap f = Stream.unfoldEach (UF.lmap f UF.fromStream)

{-# NOINLINE concatMapM #-}
concatMapM :: Int -> Int -> IO ()
concatMapM outer inner = withRandomIntIO $ \n ->
    drain $ S.concatMapM
        (return . sourceUnfoldrM inner)
        (sourceUnfoldrM outer n)

concatEffect :: Int -> IO ()
concatEffect count = withRandomIntIO $ \n ->
    drain $ S.concatEffect $ return $ sourceUnfoldrM count n

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'concatEffect
inspect $ 'concatEffect `hasNoType` ''SPEC
-- inspect $ 'concatEffect `hasNoType` ''S.Step
inspect $ 'concatEffect `hasNoType` ''Fold.Step
#endif

-- concatMap Streams

{-# NOINLINE concatMapSingletonStreams #-}
concatMapSingletonStreams :: Int -> IO ()
concatMapSingletonStreams value =
    withRandomIntIO (drain . S.concatMap id . sourceConcatMapSingletonStreams value)

{-# NOINLINE concatMapStreams #-}
concatMapStreams :: Int -> Int -> IO ()
concatMapStreams outer inner =
    withRandomIntIO (S.drain . S.concatMap id . sourceConcatMapStreams outer inner)

-- concatMap and unfoldEach with an inner stream of 3 elements, generated
-- in different ways from the outer element. The elements are summed so
-- that they are computed. The helpers are called with all their arguments,
-- otherwise they are not inlined and the inner stream does not fuse.

{-# INLINE sumConcatMap3 #-}
sumConcatMap3 :: (Int -> Stream IO Int) -> Int -> IO Int
sumConcatMap3 f outer = withRandomIntIO $ \n ->
    S.fold FL.sum $ S.concatMap f (sourceUnfoldr outer n)

{-# NOINLINE concatMapFromList3 #-}
concatMapFromList3 :: Int -> IO Int
concatMapFromList3 outer =
    sumConcatMap3 (\x -> S.fromList [x, x + 1, x + 2]) outer

{-# NOINLINE concatMapCons3 #-}
concatMapCons3 :: Int -> IO Int
concatMapCons3 outer =
    sumConcatMap3
        (\x -> S.cons x $ S.cons (x + 1) $ S.fromPure (x + 2)) outer

-- The state of the inner stream is the index of the next element. The step
-- function captures the outer element, the inner stream does not fuse.
{-# NOINLINE concatMapGenerate3 #-}
concatMapGenerate3 :: Int -> IO Int
concatMapGenerate3 outer =
    sumConcatMap3 (\x -> S.generate 3 (element x)) outer

    where

    element x i =
        case i of
            0 -> x
            1 -> x + 1
            _ -> x + 2

-- The state of the inner stream is the outer element and the index of the
-- next element. The step function does not capture any variable, the inner
-- stream fuses. With GHC 9.10, @S.Stream f@ with a top-level step function
-- @f@ of two arguments, in place of the lambda, does not fuse.
data Index3 = Index3 !Int !Int

{-# INLINE stepIndex3 #-}
stepIndex3 :: Monad m => Index3 -> m (S.Step Index3 Int)
stepIndex3 (Index3 x i) =
    return
        $ case i of
            0 -> S.Yield x (Index3 x 1)
            1 -> S.Yield (x + 1) (Index3 x 2)
            2 -> S.Yield (x + 2) (Index3 x 3)
            _ -> S.Stop

{-# NOINLINE concatMapIndex3 #-}
concatMapIndex3 :: Int -> IO Int
concatMapIndex3 outer =
    sumConcatMap3 (\x -> S.Stream (\_ st -> stepIndex3 st) (Index3 x 0)) outer

{-# NOINLINE concatMapEnumerate3 #-}
concatMapEnumerate3 :: Int -> IO Int
concatMapEnumerate3 outer =
    sumConcatMap3 (\x -> S.enumerateFromTo x (x + 2)) outer

{-# INLINE sumUnfoldEach3 #-}
sumUnfoldEach3 :: Unfold IO Int Int -> Int -> IO Int
sumUnfoldEach3 unf outer = withRandomIntIO $ \n ->
    S.fold FL.sum $ S.unfoldEach unf (sourceUnfoldr outer n)

{-# NOINLINE unfoldEachFromList3 #-}
unfoldEachFromList3 :: Int -> IO Int
unfoldEachFromList3 outer =
    sumUnfoldEach3 (UF.lmap (\x -> [x, x + 1, x + 2]) UF.fromList) outer

{-# NOINLINE unfoldEachEnumerate3 #-}
unfoldEachEnumerate3 :: Int -> IO Int
unfoldEachEnumerate3 outer =
    sumUnfoldEach3 (UF.lmap (\x -> (x, x + 2)) UF.enumerateFromTo) outer

-- The index-state stream of concatMapIndex3 as an Unfold.
{-# NOINLINE unfoldEachIndex3 #-}
unfoldEachIndex3 :: Int -> IO Int
unfoldEachIndex3 outer =
    sumUnfoldEach3 (UF.Unfold stepIndex3 (\x -> return (Index3 x 0))) outer

-- A range without the overflow handling of enumerateFromTo: it does not
-- terminate if the end of the range is maxBound.
{-# NOINLINE unfoldEachUnfoldr3 #-}
unfoldEachUnfoldr3 :: Int -> IO Int
unfoldEachUnfoldr3 outer =
    sumUnfoldEach3 (UF.lmap (\x -> (x, x + 2)) (UF.unfoldr step)) outer

    where

    step (i, to) = if i <= to then Just (i, (i + 1, to)) else Nothing

-- concatMap unfoldr/unfoldr

{-# NOINLINE concatMapPure #-}
concatMapPure :: Int -> Int -> IO ()
concatMapPure outer inner = withRandomIntIO $ \n ->
    drain $ S.concatMap
        (sourceUnfoldr inner)
        (sourceUnfoldr outer n)

#ifdef INSPECTION
#if __GLASGOW_HASKELL__ >= 906
inspect $ hasNoTypeClassesExcept 'concatMapPure [''Applicative]
#else
inspect $ hasNoTypeClasses 'concatMapPure
#endif
inspect $ 'concatMapPure `hasNoType` ''SPEC
-- inspect $ 'concatMapPure `hasNoType` ''S.Step
inspect $ 'concatMapPure `hasNoType` ''Fold.Step
#endif

{-# INLINE sourceUnfoldrMUnfold #-}
sourceUnfoldrMUnfold :: Monad m => Int -> Int -> Unfold m Int Int
-- The length is strict, so that GHC unboxes it before the loop.
sourceUnfoldrMUnfold !size start = UF.unfoldrM step

    where

    step i =
        return
            $ if i < start + size
              then Just (i, i + 1)
              else Nothing

{-# NOINLINE unfoldEach #-}
unfoldEach :: Int -> Int -> IO ()
unfoldEach outer inner = withRandomIntIO $ \start -> drain $
     S.unfoldEach (sourceUnfoldrMUnfold inner start)
        $ sourceUnfoldrM outer start

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'unfoldEach
inspect $ 'unfoldEach `hasNoType` ''Producer.ConcatState
inspect $ 'unfoldEach `hasNoType` ''SPEC
inspect $ 'unfoldEach `hasNoType` ''S.Step
inspect $ 'unfoldEach `hasNoType` ''Fold.Step
#endif

{-# NOINLINE unfoldEach2 #-}
unfoldEach2 :: Int -> Int -> IO ()
unfoldEach2 outer inner = withRandomIntIO $ \start -> drain $
     S.unfoldEach (UF.carryInput (sourceUnfoldrMUnfold inner start))
        $ sourceUnfoldrM outer start

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'unfoldEach2
inspect $ 'unfoldEach2 `hasNoType` ''Producer.ConcatState
inspect $ 'unfoldEach2 `hasNoType` ''S.Step
inspect $ 'unfoldEach2 `hasNoType` ''Fold.Step
inspect $ 'unfoldEach2 `hasNoType` ''SPEC
#endif

{-# NOINLINE unfoldEach3 #-}
unfoldEach3 :: Int -> IO ()
unfoldEach3 linearCount = withRandomIntIO $ \start -> drain $ do
    S.unfoldEach (UF.carryInput (UF.lmap snd (sourceUnfoldrMUnfold nestedCount3 start)))
         $ S.unfoldEach (UF.carryInput (sourceUnfoldrMUnfold nestedCount3 start))
            $ sourceUnfoldrM nestedCount3 start
    where

    nestedCount3 = round (fromIntegral linearCount**(1/3::Double))

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'unfoldEach3
inspect $ 'unfoldEach3 `hasNoType` ''Producer.ConcatState
inspect $ 'unfoldEach3 `hasNoType` ''S.Step
inspect $ 'unfoldEach3 `hasNoType` ''Fold.Step
inspect $ 'unfoldEach3 `hasNoType` ''SPEC
#endif

{-# NOINLINE unfoldCross #-}
unfoldCross :: Int -> Int -> IO ()
unfoldCross outer inner = withRandomIntIO $ \start -> drain $
    Stream.unfoldCross
        UF.identity
        (sourceUnfoldrM outer start)
        (sourceUnfoldrM inner start)

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'unfoldCross
inspect $ 'unfoldCross `hasNoType` ''Producer.CrossState
inspect $ 'unfoldCross `hasNoType` ''Producer.ConcatState
inspect $ 'unfoldCross `hasNoType` ''S.Step
inspect $ 'unfoldCross `hasNoType` ''Fold.Step
inspect $ 'unfoldCross `hasNoType` ''SPEC
#endif

-------------------------------------------------------------------------------
-- Fold Many
-------------------------------------------------------------------------------

{-# NOINLINE foldMany #-}
foldMany :: Int -> IO ()
foldMany value =
    withStream value $
          Common.drain
        . fmap getSum
        . S.foldMany (FL.take 2 FL.mconcat)
        . fmap Sum

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'foldMany
inspect $ 'foldMany `hasNoType` ''S.Step
inspect $ 'foldMany `hasNoType` ''S.FoldMany
inspect $ 'foldMany `hasNoType` ''FL.Step
inspect $ 'foldMany `hasNoType` ''SPEC
#endif

{-# NOINLINE foldMany1 #-}
foldMany1 :: Int -> IO ()
foldMany1 value =
    withStream value $
          Common.drain
        . fmap getSum
        . S.foldManyPost (FL.take 2 FL.mconcat)
        . fmap Sum

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'foldMany1
inspect $ 'foldMany1 `hasNoType` ''S.Step
inspect $ 'foldMany1 `hasNoType` ''S.FoldManyPost
inspect $ 'foldMany1 `hasNoType` ''FL.Step
inspect $ 'foldMany1 `hasNoType` ''SPEC
#endif

{-# NOINLINE refoldMany #-}
refoldMany :: Int -> IO ()
refoldMany value =
    withStream value $
          Common.drain
        . fmap getSum
        . S.refoldMany (Refold.take 2 Refold.sconcat) (return mempty)
        . fmap Sum

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'refoldMany
inspect $ 'refoldMany `hasNoType` ''S.Step
inspect $ 'refoldMany `hasNoType` ''S.FoldMany
inspect $ 'refoldMany `hasNoType` ''FL.Step
inspect $ 'refoldMany `hasNoType` ''SPEC
#endif

-- {-# INLINE refoldIterateM #-}
{-# NOINLINE refoldIterateM #-}
refoldIterateM :: Int -> IO ()
refoldIterateM value =
    withStream value $
        Common.drain
            . fmap getSum
            . S.refoldIterateM
                (Refold.take 2 Refold.sconcat) (return (Sum 0))
            . fmap Sum

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'refoldIterateM
inspect $ 'refoldIterateM `hasNoType` ''S.Step
inspect $ 'refoldIterateM `hasNoType` ''S.CIterState
inspect $ 'refoldIterateM `hasNoType` ''FL.Step
inspect $ 'refoldIterateM `hasNoType` ''Refold.Tuple'Fused
inspect $ 'refoldIterateM `hasNoType` ''SPEC
#endif

-------------------------------------------------------------------------------
-- Benchmarks
-------------------------------------------------------------------------------

{-# ANN benchmarks "HLint: ignore" #-}
benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size =
    -- Appending
    [ (SpaceO_1, benchIO "serial" $ serial2 (size `div` 2))
    , (SpaceO_1, benchIO "serial (2,2,x/4)" $ serial4 (size `div` 4))

    -- Branching
    , (SpaceO_1, benchIO "ifThenElse" $ ifThenElse2 (size `div` 2))

    -- Zipping
    , (SpaceO_1, benchIO "zipWith" $ zipWith size)
    , (SpaceO_1, benchIO "zipWithM" $ zipWithM size)

    -- concatMap
    , (SpaceO_1, benchIO "concatEffect input=unfoldrM:Max" $ concatEffect size)
    , (SpaceO_1, benchIO "concatMap input=unfoldrM:2 inner=unfoldrM:Max/2" $
          concatMap 2 (size `div` 2))
    , (SpaceO_1, benchIO "concatMap input=unfoldr:Max inner=unfoldr:1" $
          concatMapPure size 1)
    , (SpaceO_1, benchIO
          "concatMap input=unfoldr:sqrt(Max) inner=unfoldr:sqrt(Max)"
          $ concatMapPure sqrtVal sqrtVal)
    , (SpaceO_1, benchIO "concatMap input=unfoldr:1 inner=unfoldr:Max" $
          concatMapPure 1 size)
    , (SpaceO_1, benchIO "concatMap input=unfoldrM:Max inner=unfoldrM:1" $
          concatMap size 1)
    , (SpaceO_1, benchIO
          "concatMap input=unfoldrM:sqrt(Max) inner=unfoldrM:sqrt(Max)"
          $ concatMap sqrtVal sqrtVal)
    , (SpaceO_1, benchIO "concatMap input=unfoldrM:1 inner=unfoldrM:Max" $
          concatMap 1 size)
    -- Using boxed values/streams may have entirely different perf profile
    , (SpaceO_1, benchIO "concatMap id input=unfoldr:Max inner=fromPure:1" $
          concatMapSingletonStreams size)
    , (SpaceO_1, benchIO "concatMap id input=unfoldr:Max inner=unfoldr:1" $
          concatMapStreams size 1)
    , (SpaceO_1, benchIO
          "concatMap id input=unfoldr:sqrt(Max) inner=unfoldr:sqrt(Max)"
          $ concatMapStreams sqrtVal sqrtVal)
    , (SpaceO_1, benchIO "concatMap id input=unfoldr:1 inner=unfoldr:Max" $
          concatMapStreams 1 size)
    , (SpaceO_1, benchIO "concatMapM input=unfoldrM:Max inner=unfoldrM:1" $
          concatMapM size 1)
    , (SpaceO_1, benchIO
          "concatMapM input=unfoldrM:sqrt(Max) inner=unfoldrM:sqrt(Max)"
          $ concatMapM sqrtVal sqrtVal)
    , (SpaceO_1, benchIO "concatMapM input=unfoldrM:1 inner=unfoldrM:Max" $
          concatMapM 1 size)
    , (SpaceO_1, benchIO
          "concatMapM depth=2 input=unfoldrM:sqrt(Max) inner=fromPure:1"
          $ concatMapM2 sqrtVal)
    , (SpaceO_1, benchIO
          "concatMapM depth=3 input=unfoldrM:cbrt(Max) inner=fromPure:1"
          $ concatMapM3 cubertVal)

    -- unfoldEach
    , (SpaceO_1, benchIO "unfoldEach input=unfoldrM:Max inner=unfoldrM:1" $
          unfoldEach size 1)
    , (SpaceO_1, benchIO
          "unfoldEach input=unfoldrM:sqrt(Max) inner=unfoldrM:sqrt(Max)"
          $ unfoldEach sqrtVal sqrtVal)
    , (SpaceO_1, benchIO "unfoldEach input=unfoldrM:1 inner=unfoldrM:Max" $
          unfoldEach 1 size)
    , (SpaceO_1, benchIO
          "unfoldEach input=unfoldrM:Max inner=carryInput.unfoldrM:1"
          $ unfoldEach2 size 1)
    , (SpaceO_1, benchIO
          ("unfoldEach input=unfoldrM:sqrt(Max)"
              ++ " inner=carryInput.unfoldrM:sqrt(Max)")
          $ unfoldEach2 sqrtVal sqrtVal)
    , (SpaceO_1, benchIO
          "unfoldEach input=unfoldrM:1 inner=carryInput.unfoldrM:Max"
          $ unfoldEach2 1 size)
    , (SpaceO_1, benchIO
          ("unfoldEach depth=2 input=unfoldrM:cbrt(Max)"
              ++ " inner=carryInput.unfoldrM:cbrt(Max)")
          $ unfoldEach3 size)
    , (SpaceO_1, benchIO
          "unfoldEach input=unfoldrM:Max inner=fromStream.unfoldrM:1"
          $ concatMapViaUnfoldEach size 1)
    , (SpaceO_1, benchIO
          ("unfoldEach input=unfoldrM:sqrt(Max)"
              ++ " inner=fromStream.unfoldrM:sqrt(Max)")
          $ concatMapViaUnfoldEach sqrtVal sqrtVal)
    , (SpaceO_1, benchIO
          "unfoldEach input=unfoldrM:1 inner=fromStream.unfoldrM:Max"
          $ concatMapViaUnfoldEach 1 size)
    , (SpaceO_1, benchIO "unfoldCross input=unfoldrM:Max inner=unfoldrM:1" $
          unfoldCross size 1)
    , (SpaceO_1, benchIO
          "unfoldCross input=unfoldrM:sqrt(Max) inner=unfoldrM:sqrt(Max)"
          $ unfoldCross sqrtVal sqrtVal)
    , (SpaceO_1, benchIO "unfoldCross input=unfoldrM:1 inner=unfoldrM:Max" $
          unfoldCross 1 size)

    -- Generating a small inner stream (inner=3) for concatMap/unfoldEach
    , (SpaceO_1, benchIO "concatMap input=unfoldr:Max/3 inner=fromList:3" $
          concatMapFromList3 (size `div` 3))
    , (SpaceO_1, benchIO "concatMap input=unfoldr:Max/3 inner=cons:3" $
          concatMapCons3 (size `div` 3))
    , (SpaceO_1, benchIO "concatMap input=unfoldr:Max/3 inner=generate:3" $
          concatMapGenerate3 (size `div` 3))
    , (SpaceO_1, benchIO "concatMap input=unfoldr:Max/3 inner=index:3" $
          concatMapIndex3 (size `div` 3))
    , (SpaceO_1, benchIO
          "concatMap input=unfoldr:Max/3 inner=enumerateFromTo:3"
          $ concatMapEnumerate3 (size `div` 3))
    , (SpaceO_1, benchIO "unfoldEach input=unfoldr:Max/3 inner=fromList:3" $
          unfoldEachFromList3 (size `div` 3))
    , (SpaceO_1, benchIO
          "unfoldEach input=unfoldr:Max/3 inner=enumerateFromTo:3"
          $ unfoldEachEnumerate3 (size `div` 3))
    , (SpaceO_1, benchIO "unfoldEach input=unfoldr:Max/3 inner=unfoldr:3" $
          unfoldEachUnfoldr3 (size `div` 3))
    , (SpaceO_1, benchIO "unfoldEach input=unfoldr:Max/3 inner=index:3" $
          unfoldEachIndex3 (size `div` 3))

    -- Fold Many
    , (SpaceO_1, benchIO "foldMany" $ foldMany size)
    , (SpaceO_1, benchIO "foldMany1" $ foldMany1 size)
    , (SpaceO_1, benchIO "refoldMany" $ refoldMany size)
    , (SpaceO_1, benchIO "refoldIterateM" $ refoldIterateM size)
    ]

    where

    sqrtVal = round $ sqrt (fromIntegral size :: Double) -- double nested loop
    cubertVal = round (fromIntegral size**(1/3::Double)) -- triple nested loop
