-- XXX We are using head/tail at one place
#if __GLASGOW_HASKELL__ >= 908
{-# OPTIONS_GHC -Wno-x-partial #-}
#endif

-- |
-- Module      : Streamly.Test.Data.Stream.Prelude.Time
-- Copyright   : (c) 2019 Composewell technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Test.Data.Stream.Prelude.Time (main) where

import Control.Concurrent
    ( forkIO, myThreadId, newEmptyMVar, putMVar, takeMVar, threadDelay
    , tryReadMVar
    )
import Control.Exception
    (SomeException, catch, onException, uninterruptibleMask_)
import Control.Monad (forM_, when)
import Data.IORef
    (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, isNothing)
import System.Timeout (timeout)
#ifdef DEVBUILD
import Data.Int (Int64)
import Streamly.Internal.Data.Time.Clock (Clock(Monotonic), getTime)
import Streamly.Internal.Data.Time.Units
       (AbsTime, NanoSecond64(..), toRelTime64, diffAbsTime64)
#endif

import qualified Streamly.Internal.Data.Fold as Fold
import qualified Streamly.Internal.Data.Fold.Prelude as Fold
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Stream.Prelude as Stream


import Test.Hspec as H

#ifdef DEVBUILD
tenPow8 :: Int64
tenPow8 = 10^(8 :: Int)

tenPow7 :: Int64
tenPow7 = 10^(7 :: Int)

takeDropTime :: NanoSecond64
takeDropTime = NanoSecond64 $ 5 * tenPow8

checkTakeDropTime :: (Maybe AbsTime, Maybe AbsTime) -> IO Bool
checkTakeDropTime (mt0, mt1) = do
    let graceTime = NanoSecond64 $ 8 * tenPow7
    case mt0 of
        Nothing -> return True
        Just t0 ->
            case mt1 of
                Nothing -> return True
                Just t1 -> do
                    let tMax = toRelTime64 (takeDropTime + graceTime)
                    let tMin = toRelTime64 (takeDropTime - graceTime)
                    let t = diffAbsTime64 t1 t0
                    let r = t >= tMin && t <= tMax
                    when (not r) $ putStrLn $
                        "t = " ++ show t ++
                        " tMin = " ++ show tMin ++
                        " tMax = " ++ show tMax
                    return r

testTakeInterval :: IO Bool
testTakeInterval = do
    r <-
         Stream.fold (Fold.tee Fold.one Fold.latest)
        $ Stream.takeInterval (fromIntegral takeDropTime * 10**(-9))
        $ Stream.repeatM (threadDelay 1000 >> getTime Monotonic)
    checkTakeDropTime r

testDropInterval :: IO Bool
testDropInterval = do
    t0 <- getTime Monotonic
    mt1 <-
         Stream.fold Fold.one
        $ Stream.dropInterval (fromIntegral takeDropTime * 10**(-9))
        $ Stream.repeatM (threadDelay 1000 >> getTime Monotonic)
    checkTakeDropTime (Just t0, mt1)
#endif

-- The tests below do not measure time, they only use intervals that are either
-- much longer or much shorter than the time taken by the stream.

longInterval :: Double
longInterval = 100

shortInterval :: Double
shortInterval = 0.1

-- | An endless stream of consecutive numbers, one every millisecond.
slowEnumeration :: Stream.Stream IO Int
slowEnumeration =
    Stream.mapM (\x -> threadDelay 1000 >> return x) (Stream.enumerateFrom 1)

takeIntervalAll :: IO [Int]
takeIntervalAll =
    Stream.fold Fold.toList
        $ Stream.takeInterval longInterval
        $ Stream.fromList [1..10]

dropIntervalAll :: IO [Int]
dropIntervalAll =
    Stream.fold Fold.toList
        $ Stream.dropInterval longInterval
        $ Stream.fromList [1..10]

-- Zero, negative and NaN intervals.
takeIntervalOf :: Double -> IO [Int]
takeIntervalOf d =
    Stream.fold Fold.toList
        $ Stream.takeInterval d
        $ Stream.fromList [1..10]

dropIntervalOf :: Double -> IO [Int]
dropIntervalOf d =
    Stream.fold Fold.toList
        $ Stream.dropInterval d
        $ Stream.fromList [1..10]

dropInterval_Of :: Double -> IO [Int]
dropInterval_Of d =
    Stream.fold Fold.toList
        $ Stream.dropInterval_ d
        $ Stream.fromList [1..10]

-- The first element is generated after the end of the interval, by an action
-- started before it: dropInterval yields it, dropInterval_ drops it.
slowStart :: Stream.Stream IO Int
slowStart =
    Stream.mapM (\x -> when (x == 1) (threadDelay 300000) >> return x)
        $ Stream.fromList [1..3]

nan :: Double
nan = 0 / 0

-- The stream blocks for a long time after its first element, takeInterval
-- must end it at the end of the interval nevertheless.
takeIntervalBlocked :: IO (Maybe [Int])
takeIntervalBlocked =
    timeout 10000000
        $ Stream.fold Fold.toList
        $ Stream.takeInterval shortInterval
        $ Stream.mapM (\x -> when (x > 1) (threadDelay 100000000) >> return x)
        $ Stream.fromList [1..10]

parTakeIntervalOf :: Int -> Double -> IO [Int]
parTakeIntervalOf size d =
    Stream.fold Fold.toList
        $ Stream.parTakeInterval (Stream.maxBuffer size) d
        $ Stream.fromList [1..10]

-- The end of the stream must not wait for the timer.
parTakeIntervalAll :: Int -> IO (Maybe [Int])
parTakeIntervalAll size =
    timeout 10000000 $ parTakeIntervalOf size longInterval

-- The stream is endless and faster than the consumer, so the buffer is full
-- most of the time. The timer must end the stream nevertheless. The consumer
-- takes the elements in the buffer after the interval, at up to 15 ms each on
-- Windows, so the buffer sizes are small; the default size is 1500.
parTakeIntervalPrefix :: Int -> IO Bool
parTakeIntervalPrefix size = do
    r <-
        timeout 10000000
            $ Stream.fold Fold.toList
            $ Stream.mapM (\x -> threadDelay 100 >> return x)
            $ Stream.parTakeInterval (Stream.maxBuffer size) shortInterval
            $ Stream.enumerateFrom 1
    return $ case r of
        Just xs -> not (null xs) && xs == [1..length xs]
        Nothing -> False

-- The stream ends before the interval, all its elements must be yielded even
-- if they are in the buffer when it ends.
parTakeIntervalSlowConsumer :: IO [Int]
parTakeIntervalSlowConsumer =
    Stream.fold Fold.toList
        $ Stream.mapM (\x -> threadDelay 1000 >> return x)
        $ Stream.parTakeInterval id longInterval
        $ Stream.fromList [1..100]

-- The stream generates an element every millisecond, the consumer takes one
-- every 5 milliseconds. The elements in the buffer must be yielded, and the
-- stream must not start any action after the end of the interval, so it
-- generates at most one element more than the consumer receives: the element
-- of the action in progress at the end of the interval.
--
-- With promptStop and no buffer limit, at the end of the interval the buffer
-- has most of the elements generated in the interval, consuming them takes
-- several times the interval. With takeInterval, a buffer size of 1, the
-- stream stops without promptStop.
parTakeIntervalStop ::
    (Double -> Stream.Stream IO Int -> Stream.Stream IO Int) -> IO Bool
parTakeIntervalStop f = do
    count <- newIORef (0 :: Int)
    let incr = atomicModifyIORef' count (\n -> (n + 1, ()))
    r <-
        timeout 10000000
            $ Stream.fold Fold.toList
            $ Stream.mapM (\x -> threadDelay 5000 >> return x)
            $ f shortInterval
            $ Stream.mapM (\x -> threadDelay 1000 >> incr >> return x)
            $ Stream.enumerateFrom 1
    -- The stream is stopped by another thread, give it the time to do that.
    threadDelay 50000
    n1 <- readIORef count
    -- Give a stream that was not stopped the time to generate more elements.
    threadDelay 100000
    n2 <- readIORef count
    return $ case r of
        Just xs -> xs == [1..length xs] && n1 <= length xs + 1 && n2 == n1
        Nothing -> False

-- The evaluation of the stream cannot be interrupted, the stream must end
-- without waiting for it.
parTakeIntervalUninterruptible :: IO Bool
parTakeIntervalUninterruptible = do
    done <- newEmptyMVar
    Stream.fold Fold.drain
        $ Stream.parTakeInterval id shortInterval
        $ Stream.fromEffect
        $ uninterruptibleMask_ (threadDelay 3000000 >> putMVar done ())
    isNothing <$> tryReadMVar done

-- The evaluation of the stream must be aborted at the end of the interval.
parTakeIntervalAbort :: IO Bool
parTakeIntervalAbort = do
    aborted <- newEmptyMVar
    Stream.fold Fold.drain
        $ Stream.parTakeInterval id shortInterval
        $ Stream.fromEffect
        $ threadDelay 100000000 `onException` putMVar aborted ()
    isJust <$> timeout 10000000 (takeMVar aborted)

-- The stream must not be evaluated ahead of the consumer: the number of
-- elements generated is the number of elements consumed.
takeIntervalNoRunAhead :: IO (Int, Int)
takeIntervalNoRunAhead = do
    ref <- newIORef (0 :: Int)
    xs <-
        Stream.fold Fold.toList
            $ Stream.take 5
            $ Stream.takeInterval longInterval
            $ Stream.mapM (\x -> modifyIORef' ref (+ 1) >> return x)
            $ Stream.enumerateFrom (1 :: Int)
    threadDelay 100000
    n <- readIORef ref
    return (length xs, n)

takeIntervalSameThread :: IO Bool
takeIntervalSameThread = do
    me <- myThreadId
    ref <- newIORef True
    Stream.fold Fold.drain
        $ Stream.takeInterval longInterval
        $ Stream.mapM (\_ -> myThreadId >>= \t -> writeIORef ref (t == me))
        $ Stream.fromList [1..10 :: Int]
    readIORef ref

-- The action generating the second element catches the exception that
-- interrupts it and goes on. The stream ends when the action returns.
takeIntervalSwallowed :: IO (Maybe [Int])
takeIntervalSwallowed =
    timeout 10000000
        $ Stream.fold Fold.toList
        $ Stream.takeInterval shortInterval
        $ Stream.mapM (\x -> when (x > 1) swallow >> return x)
        $ Stream.fromList [1..10]

    where

    swallow = threadDelay 100000000 `catch` goOn

    goOn :: SomeException -> IO ()
    goOn _ = threadDelay 100000

-- When the consumer runs under uninterruptibleMask the action in progress at
-- the end of the interval cannot be interrupted. The stream ends when that
-- action returns, and its element is discarded. The stream is run in another
-- thread because a timeout cannot interrupt it either.
takeIntervalUninterruptible :: IO (Maybe [Int])
takeIntervalUninterruptible = do
    result <- newEmptyMVar
    _ <- forkIO $ uninterruptibleMask_ run >>= putMVar result
    timeout 10000000 (takeMVar result)

    where

    run =
        Stream.fold Fold.toList
            $ Stream.takeInterval 0.25
            $ Stream.mapM (\x -> threadDelay 100000 >> return x)
            $ Stream.fromList [1..10]

-- An interval that overflows an Int64 when converted to nanoseconds.
dropIntervalHuge :: Double -> IO [Int]
dropIntervalHuge d =
    Stream.fold Fold.toList
        $ Stream.dropInterval d
        $ Stream.fromList [1..10]

takeInterval_Of :: Double -> IO [Int]
takeInterval_Of d =
    Stream.fold Fold.toList
        $ Stream.takeInterval_ d
        $ Stream.fromList [1..10]

takeInterval_Prefix :: IO Bool
takeInterval_Prefix = do
    xs <-
        Stream.fold Fold.toList
            $ Stream.takeInterval_ shortInterval slowEnumeration
    return $ not (null xs) && xs == [1..length xs]

-- The second element is generated after the end of the interval, by an action
-- started before it. takeInterval_ does not interrupt the action, and yields
-- the element. No action is started after the end of the interval.
takeInterval_Blocked :: IO [Int]
takeInterval_Blocked =
    Stream.fold Fold.toList
        $ Stream.takeInterval_ shortInterval
        $ Stream.mapM (\x -> when (x > 1) (threadDelay 300000) >> return x)
        $ Stream.fromList [1..10]

-- The loop does not allocate, so the timer thread of takeInterval_ runs only if
-- the loop yields the CPU. A loop that never yields cannot be interrupted, so
-- the stream is finite: if the timer thread does not run, the loop ends by
-- itself after several seconds, having taken all the elements. The number of
-- elements must fit in an Int of 32 bits, for the JavaScript backend.
takeInterval_Spin :: IO Bool
takeInterval_Spin = do
    let total = 2000000000 :: Int
    n <-
        Stream.fold Fold.length
            $ Stream.takeInterval_ shortInterval
            $ Stream.enumerateFromTo 1 total
    return $ n < total

-- The stream is endless, so this returns only if takeInterval ends it. The
-- elements taken must be the beginning of the stream.
takeIntervalPrefix :: IO Bool
takeIntervalPrefix = do
    xs <-
        Stream.fold Fold.toList
            $ Stream.takeInterval shortInterval slowEnumeration
    return $ not (null xs) && xs == [1..length xs]

-- The elements that remain must be a suffix of the stream, starting after the
-- first element.
dropIntervalSuffix :: IO Bool
dropIntervalSuffix = do
    xs <-
        Stream.fold Fold.toList
            $ Stream.take 10
            $ Stream.dropInterval shortInterval slowEnumeration
    return $ case xs of
        x : _ -> x > 1 && xs == [x .. x + 9]
        [] -> False

-- The inputs arrive at 0, 0.2, 0.4, 0.6 seconds and so on.
slowInput :: Stream.Stream IO Int
slowInput = Stream.delay 0.2 $ Stream.fromList [1..10]

foldTakeIntervalOf :: Double -> IO [Int]
foldTakeIntervalOf d = Stream.fold (Fold.takeInterval d Fold.toList) slowInput

foldTakeInterval_Of :: Double -> IO [Int]
foldTakeInterval_Of d = Stream.fold (Fold.takeInterval_ d Fold.toList) slowInput

-- No input is lost when the fold is used repeatedly.
foldTakeInterval_Many :: IO [[Int]]
foldTakeInterval_Many =
    Stream.fold Fold.toList
        $ Stream.foldMany (Fold.takeInterval_ 0.5 Fold.toList) slowInput

-- A fused loop that does not allocate never yields the CPU on its own, the
-- fold must let the timer thread run. See takeInterval_Spin.
foldTakeIntervalSpin :: IO Bool
foldTakeIntervalSpin = do
    let total = 2000000000 :: Int
    n <-
        Stream.fold (Fold.takeInterval shortInterval Fold.length)
            $ Stream.enumerateFromTo 1 total
    return $ n < total

foldTakeInterval_Spin :: IO Bool
foldTakeInterval_Spin = do
    let total = 2000000000 :: Int
    n <-
        Stream.fold (Fold.takeInterval_ shortInterval Fold.length)
            $ Stream.enumerateFromTo 1 total
    return $ n < total

moduleName :: String
moduleName = "Data.Stream.Time"

main :: IO ()
main = hspec
  $ H.parallel
#ifdef COVERAGE_BUILD
  $ modifyMaxSuccess (const 10)
#endif
  $ describe moduleName $ do
#ifdef DEVBUILD
        describe "Filtering" $ do
            it "takeInterval" (testTakeInterval `shouldReturn` True)
#ifdef INCLUDE_FLAKY_TESTS
            it "dropInterval" (testDropInterval `shouldReturn` True)
#endif
#endif
        describe "Trimming" $ do
            it "takeInterval takes all the elements within the interval"
                (takeIntervalAll `shouldReturn` [1..10])
            it "takeInterval ends the stream after the interval"
                (takeIntervalPrefix `shouldReturn` True)
            it "dropInterval drops all the elements within the interval"
                (dropIntervalAll `shouldReturn` [])
            it "dropInterval yields the elements after the interval"
                (dropIntervalSuffix `shouldReturn` True)
            it "takeInterval takes nothing if the interval is zero"
                (takeIntervalOf 0 `shouldReturn` [])
            it "takeInterval takes nothing if the interval is negative"
                (takeIntervalOf (-1) `shouldReturn` [])
            it "takeInterval takes nothing if the interval is NaN"
                (takeIntervalOf nan `shouldReturn` [])
            it "takeInterval ends a blocked stream after the interval"
                (takeIntervalBlocked `shouldReturn` Just [1])
            it "parTakeInterval takes nothing if the interval is zero"
                (parTakeIntervalOf 1 0 `shouldReturn` [])
            describe "parTakeInterval takes all within the interval"
                $ forM_ [-1, 0, 1, 2] $ \size ->
                    it ("buffer size " ++ show size)
                        (parTakeIntervalAll size `shouldReturn` Just [1..10])
            describe "parTakeInterval ends the stream after the interval"
                $ forM_ [1, 2, 100] $ \size ->
                    it ("buffer size " ++ show size)
                        (parTakeIntervalPrefix size `shouldReturn` True)
            it "parTakeInterval drains the buffer when the stream ends"
                (parTakeIntervalSlowConsumer `shouldReturn` [1..100])
            it "parTakeInterval yields the buffer and stops the stream"
                (parTakeIntervalStop
                    (Stream.parTakeInterval
                        (Stream.promptStop True . Stream.maxBuffer (-1)))
                    `shouldReturn` True)
            it "takeInterval stops the stream at the end of the interval"
                (parTakeIntervalStop Stream.takeInterval `shouldReturn` True)
            it "parTakeInterval does not wait for the stream to stop"
                (parTakeIntervalUninterruptible `shouldReturn` True)
            it "parTakeInterval aborts the stream after the interval"
                (parTakeIntervalAbort `shouldReturn` True)
            it "takeInterval does not evaluate the stream ahead"
                (takeIntervalNoRunAhead `shouldReturn` (5, 5))
            it "takeInterval evaluates the stream in the same thread"
                (takeIntervalSameThread `shouldReturn` True)
            it "takeInterval ends a stream that catches the interruption"
                (takeIntervalSwallowed `shouldReturn` Just [1])
            it "takeInterval ends the stream under uninterruptibleMask"
                (takeIntervalUninterruptible `shouldReturn` Just [1, 2])
            it "takeInterval_ takes all the elements within the interval"
                (takeInterval_Of longInterval `shouldReturn` [1..10])
            it "takeInterval_ takes all the elements if the interval is infinite"
                (takeInterval_Of (1/0) `shouldReturn` [1..10])
            it "takeInterval_ ends the stream after the interval"
                (takeInterval_Prefix `shouldReturn` True)
            it "takeInterval_ takes nothing if the interval is zero"
                (takeInterval_Of 0 `shouldReturn` [])
            it "takeInterval_ takes nothing if the interval is negative"
                (takeInterval_Of (-1) `shouldReturn` [])
            it "takeInterval_ takes nothing if the interval is NaN"
                (takeInterval_Of nan `shouldReturn` [])
            it "takeInterval_ yields the element of an action in progress"
                (takeInterval_Blocked `shouldReturn` [1,2])
            it "takeInterval_ ends a loop that never yields the CPU"
                (takeInterval_Spin `shouldReturn` True)
            it "dropInterval drops nothing if the interval is zero"
                (dropIntervalOf 0 `shouldReturn` [1..10])
            it "dropInterval drops nothing if the interval is negative"
                (dropIntervalOf (-1) `shouldReturn` [1..10])
            it "dropInterval drops nothing if the interval is NaN"
                (dropIntervalOf nan `shouldReturn` [1..10])
            it "dropInterval drops everything if the interval is 1e10 seconds"
                (dropIntervalHuge 1e10 `shouldReturn` [])
            it "dropInterval drops everything if the interval is 1e300 seconds"
                (dropIntervalHuge 1e300 `shouldReturn` [])
            it "dropInterval drops everything if the interval is infinite"
                (dropIntervalHuge (1/0) `shouldReturn` [])
            it "dropInterval yields the element of an action in progress"
                (Stream.fold Fold.toList
                    (Stream.dropInterval shortInterval slowStart)
                    `shouldReturn` [1,2,3])
            it "dropInterval_ drops the element of an action in progress"
                (Stream.fold Fold.toList
                    (Stream.dropInterval_ shortInterval slowStart)
                    `shouldReturn` [2,3])
            it "dropInterval_ drops nothing if the interval is zero"
                (dropInterval_Of 0 `shouldReturn` [1..10])
            it "dropInterval_ drops nothing if the interval is negative"
                (dropInterval_Of (-1) `shouldReturn` [1..10])
            it "dropInterval_ drops nothing if the interval is NaN"
                (dropInterval_Of nan `shouldReturn` [1..10])
            it "dropInterval_ drops everything within the interval"
                (dropInterval_Of longInterval `shouldReturn` [])
            it "dropInterval_ drops everything if the interval is infinite"
                (dropInterval_Of (1/0) `shouldReturn` [])
        describe "Fold" $ do
            it "takeInterval discards the input arriving after the interval"
                (foldTakeIntervalOf 0.5 `shouldReturn` [1,2,3])
            it "takeInterval folds nothing if the interval is zero"
                (foldTakeIntervalOf 0 `shouldReturn` [])
            it "takeInterval folds nothing if the interval is negative"
                (foldTakeIntervalOf (-1) `shouldReturn` [])
            it "takeInterval folds nothing if the interval is NaN"
                (foldTakeIntervalOf nan `shouldReturn` [])
            it "takeInterval folds everything if the interval is infinite"
                (foldTakeIntervalOf (1/0) `shouldReturn` [1..10])
            it "takeInterval ends a loop that never yields the CPU"
                (foldTakeIntervalSpin `shouldReturn` True)
            it "takeInterval_ folds the input arriving after the interval"
                (foldTakeInterval_Of 0.5 `shouldReturn` [1,2,3,4])
            it "takeInterval_ folds nothing if the interval is zero"
                (foldTakeInterval_Of 0 `shouldReturn` [])
            it "takeInterval_ folds nothing if the interval is negative"
                (foldTakeInterval_Of (-1) `shouldReturn` [])
            it "takeInterval_ folds nothing if the interval is NaN"
                (foldTakeInterval_Of nan `shouldReturn` [])
            it "takeInterval_ folds everything if the interval is infinite"
                (foldTakeInterval_Of (1/0) `shouldReturn` [1..10])
            it "takeInterval_ loses no input when used repeatedly"
                (foldTakeInterval_Many
                    `shouldReturn` [[1,2,3,4],[5,6,7],[8,9,10]])
            it "takeInterval_ ends a loop that never yields the CPU"
                (foldTakeInterval_Spin `shouldReturn` True)
