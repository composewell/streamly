-- |
-- Module      : Streamly.Test.Data.Stream.Prelude.Concurrent
-- Copyright   : (c) 2020 Composewell Technologies
--
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Test.Data.Stream.Prelude.Concurrent (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, try)
import Control.Monad (replicateM, when)
import Control.Monad.Catch (throwM)
import Data.Function ( (&) )
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe ( isJust, fromJust )
import Data.Word (Word8)
import Streamly.Data.Stream (Stream)
import Streamly.Internal.Data.Atomics (readCounter)
import System.Timeout (timeout)
import Test.Hspec.QuickCheck
import Test.QuickCheck (Testable, Property, choose, forAll)
import Test.QuickCheck.Monadic (monadicIO, run)
import Test.Hspec as H

import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Stream.Prelude as Stream
import qualified Streamly.Internal.Data.Stream.Prelude as Async

import Streamly.Test.Common (withNumTests, listEquals)

#ifdef DEVBUILD
import Data.Int (Int64)
import Streamly.Internal.Data.Time.Units
       (AbsTime, NanoSecond64(..), toRelTime64, diffAbsTime64)
import Streamly.Internal.Data.Time.Clock (Clock(Monotonic), getTime)
#endif

moduleName :: String
moduleName = "Data.Stream.Concurrent"

-------------------------------------------------------------------------------
-- Utilities
-------------------------------------------------------------------------------

sortEq :: Ord a => [a] -> [a] -> Bool
sortEq a b = sort a == sort b

cmp :: (Show a, Ord a) => ([a] -> [a] -> Bool) -> [a] -> Stream IO a -> Property
cmp eq list s =
    monadicIO $ do
        stream <- run $ sort <$> Stream.fold Fold.toList  s
        listEquals eq stream list

prop1 :: Testable prop => String -> prop -> SpecWith ()
prop1 x y = modifyMaxSuccess (const 1) $ prop x y

-- Coverage build takes too long with default number of tests
maxTestCount :: Int
#ifdef DEVBUILD
maxTestCount = 100
#else
maxTestCount = 10
#endif

transformCombineFromList ::
       ([Int] -> Stream IO Int)
    -> ([Int] -> [Int] -> Bool)
    -> ([Int] -> [Int])
    -> (Stream IO Int -> Stream IO Int)
    -> [Int]
    -> [Int]
    -> [Int]
    -> Property
transformCombineFromList constr eq listOp op a b c =
    withNumTests maxTestCount $
        monadicIO $ do
            let s1 = op (Async.parList id [constr b, constr c])
            let s2 = Async.parList id [constr a, s1]
            stream <- run (Stream.fold Fold.toList s2)
            let list = a <> listOp (b <> c)
            listEquals eq stream list

commonOpConfigs :: [(String, Async.Config -> Async.Config)]
commonOpConfigs =
    [ ("default", id)
#ifndef COVERAGE_BUILD
    , ("rate AvgRate 10000", Async.avgRate 10000)
    , ("rate Nothing", Async.rate Nothing)
    , ("maxBuffer 0", Async.maxBuffer 0)
    , ("maxThreads 0", Async.maxThreads 0)
    , ("maxThreads 1", Async.maxThreads 1)
    , ("eager", Async.eager True)
    -- XXX Need to use an unsorted eq operation for ahead
    , ("ordered", Async.ordered True)
    , ("eager ordered", Async.eager True . Async.ordered True)
    , ("eager interleaved", Async.eager True . Async.interleaved True)
#ifdef USE_LARGE_MEMORY
    , ("maxThreads -1", Async.maxThreads (-1))
#endif
#endif
    ]

opConfigs :: [(String, Async.Config -> Async.Config)]
opConfigs = commonOpConfigs
    ++ [
#ifndef COVERAGE_BUILD
              ("maxBuffer 1", Async.maxBuffer 1)
#endif
    ]

makeSpec :: [(String, a)] -> (a -> Spec) -> Spec
makeSpec cfg spec = mapM_ (\(desc, arg) -> describe desc $ spec arg) cfg

asyncSpec :: ((Async.Config -> Async.Config) -> Spec) -> Spec
asyncSpec =
    makeSpec $ opConfigs
#ifndef COVERAGE_BUILD
        <> [("maxBuffer (-1)", Async.maxBuffer (-1))]
#endif

-------------------------------------------------------------------------------
-- Compose with MonadThrow
-------------------------------------------------------------------------------

newtype ExampleException = ExampleException String deriving (Eq, Show, Ord)

instance Exception ExampleException

exceptionPropagation ::
    (Stream IO Int -> Stream IO Int -> Stream IO Int) -> Spec
exceptionPropagation f = do
    it "append throwM, nil" $
        try (tl (Stream.fromEffect (throwM (ExampleException "E")) `f` Stream.nil))
        `shouldReturn`
            (Left (ExampleException "E") :: Either ExampleException [Int])
    it "append nil, throwM" $
        try (tl (Stream.nil `f` Stream.fromEffect (throwM (ExampleException "E"))))
        `shouldReturn`
            (Left (ExampleException "E") :: Either ExampleException [Int])
    it "append nested throwM" $ do
        let nested =
                Stream.fromList [1..10]
                    `f` Stream.fromEffect (throwM (ExampleException "E"))
                    `f` Stream.fromList [1..10]
        try (tl (Stream.nil `f` nested `f` Stream.fromList [1..10]))
            `shouldReturn`
                (Left (ExampleException "E")
                    :: Either ExampleException [Int])
    it "sequence throwM" $
        let stream = Stream.fromList [throwM (ExampleException "E")]
         in try (tl (Stream.nil `f` Async.parSequence id stream))
            `shouldReturn`
                (Left (ExampleException "E") :: Either ExampleException [Int])

    it "concatMap throwM" $ do
        let s1 = Async.parList id $ fmap Stream.fromPure [1..4]
            s2 = Async.parList id $ fmap Stream.fromPure [5..8]
        try $ tl (
            let bind = flip (Async.parConcatMap id)
             in bind s1 $ \x ->
                bind s2 $ \y ->
                    if x + y > 10
                    then Stream.fromEffect (throwM (ExampleException "E"))
                    else Stream.fromPure (x + y)
            )
        `shouldReturn`
            (Left (ExampleException "E") :: Either ExampleException [Int])

    where

    tl = Stream.fold Fold.toList

---------------------------------------------------------------------------
-- Time ordering
---------------------------------------------------------------------------

#ifdef DEVBUILD
timeOrdering :: ([Stream IO Int] -> Stream IO Int) -> Spec
timeOrdering f = do
    it "Parallel event ordering check" $
        Stream.fold Fold.toList (f [event 4, event 3, event 2, event 1])
            `shouldReturn` [1..4]

    where event n = Stream.fromEffect (threadDelay (n * 200000) >> return n)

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
          Stream.fold (Fold.tee Fold.head Fold.last)
        $ Stream.takeInterval (fromIntegral takeDropTime * 10**(-9))
        $ Stream.repeatM (threadDelay 1000 >> getTime Monotonic)
    checkTakeDropTime r

testDropInterval :: IO Bool
testDropInterval = do
    t0 <- getTime Monotonic
    mt1 <-
          Stream.fold Fold.head
        $ Stream.dropInterval (fromIntegral takeDropTime * 10**(-9))
        $ Stream.repeatM (threadDelay 1000 >> getTime Monotonic)
    checkTakeDropTime (Just t0, mt1)
#endif

-------------------------------------------------------------------------------
-- Some ad-hoc tests that failed at times
-------------------------------------------------------------------------------

takeCombined :: Int -> IO ()
takeCombined n = do
    let constr = Stream.fromList
    let s = Async.parList id [constr ([] :: [Int]), constr ([] :: [Int])]
    r <- Stream.fold Fold.toList $ Stream.take n s
    r `shouldBe` []

---------------------------------------------------------------------------
-- Main
---------------------------------------------------------------------------

constructWithLenM
    :: (Int -> Stream IO Int)
    -> (Int -> IO [Int])
    -> Word8
    -> Property
constructWithLenM mkStream mkList len =
    withNumTests maxTestCount
        $ monadicIO $ do
            stream <-
                run
                    $ Stream.fold Fold.toList
                    $ mkStream (fromIntegral len)
            list <- run $ mkList (fromIntegral len)
            listEquals (==) stream list

sequenceReplicate
    :: (Async.Config -> Async.Config)
    -> Word8
    -> Property
sequenceReplicate cfg = constructWithLenM stream list

    where

    list = flip replicateM (return 1 :: IO Int)
    stream = Async.parSequence cfg . flip Stream.replicate (return 1 :: IO Int)

drainMapM :: Monad m => (a -> m b) -> Stream m a -> m ()
drainMapM f = Stream.fold (Fold.drainMapM f)

testFromCallback :: IO Int
testFromCallback = do
    ref <- newIORef Nothing
    let stream =
           Stream.parList (Stream.eager True)
                [ fmap Just (Stream.fromCallback (setCallback ref))
                , runCallback ref
                ]
    Stream.fold Fold.sum $ fmap fromJust $ Stream.takeWhile isJust stream

    where

    setCallback ref cb = do
        writeIORef ref (Just cb)

    runCallback ref = Stream.fromEffect $ do
        cb <-
             Stream.repeatM (readIORef ref)
                & Stream.delayPost 0.1
                & Stream.mapMaybe id
                & Stream.fold Fold.one

        Stream.fromList [1..100]
            & Stream.delayPost 0.001
            & drainMapM (fromJust cb)
        threadDelay 100000
        return Nothing

-- With a buffer smaller than the output, the stopped streams must be resumed
-- in turn. The slow consumer keeps the buffer full.
testInterleavedShare :: (Stream.Config -> Stream.Config) -> IO Bool
testInterleavedShare cfg = do
    xs <-
        Stream.parList (Stream.interleaved True . Stream.maxBuffer 10 . cfg)
            [Stream.repeat (1 :: Int), Stream.repeat 2]
            & Stream.mapM (\x -> threadDelay 1000 >> return x)
            -- skip the elements buffered before the buffer is full
            & Stream.drop 100
            & Stream.take 200
            & Stream.fold Fold.toList
    return $ elem 1 xs && elem 2 xs

-- The timer keeps one worker and its buffer slot. The source keeps running if
-- maxThreads and maxBuffer are at least the number of streams.
testEagerBlocked :: IO Bool
testEagerBlocked = do
    n <-
        Stream.parList
            (Stream.eager True . Stream.maxBuffer 2 . Stream.maxThreads 2)
            [ Stream.fromEffect (threadDelay 100000 >> return Nothing)
            , Stream.repeat (Just (1 :: Int))
            ]
            & Stream.takeWhile isJust
            & Stream.fold Fold.length
    return $ n > 10

-- The results of the later actions wait for the first action, they must not
-- exceed the buffer limit. Returns the number of actions started when the first
-- action ends.
testOrderedMaxBuffer :: (Stream.Config -> Stream.Config) -> IO Int
testOrderedMaxBuffer cfg = do
    started <- newIORef (0 :: Int)
    atEnd <- newIORef 0
    let action i = do
            atomicModifyIORef' started $ \n -> (n + 1, ())
            when (i == 0) $ do
                threadDelay 200000
                readIORef started >>= writeIORef atEnd
            return i
    xs <-
        Stream.fromList [0 .. 999 :: Int]
            & Stream.parMapM (Stream.ordered True . cfg) action
            & Stream.fold Fold.toList
    xs `shouldBe` [0 .. 999]
    readIORef atEnd

-- All the streams must start even if the consumer does not read any output
-- after the first element. Returns the number of streams started.
testEagerStart :: (Stream.Config -> Stream.Config) -> IO Int
testEagerStart cfg = do
    started <- newIORef (0 :: Int)
    let start = atomicModifyIORef' started $ \n -> (n + 1, ())
        source i
            -- The output from the first stream keeps the consumer busy.
            | i == 1 = Stream.before start (Stream.fromPure ())
            | otherwise =
                Stream.before start (Stream.delayPost 0.01 (Stream.repeat ()))
        -- Wait for at most one second.
        wait n = do
            i <- readIORef started
            if i == count || n <= (0 :: Int)
            then return i
            else threadDelay 1000 >> wait (n - 1)
    r <-
        Stream.parConcatMap cfg source
            -- The streams are added after the consumer becomes busy.
            (Stream.delayPost 0.005 (Stream.fromList [1 .. count]))
            & Stream.indexed
            & Stream.mapM
                (\(i, _) -> if i == 0 then wait 1000 else return 0)
            -- Do not use Fold.one, the channel must not be garbage collected
            -- while the consumer is waiting.
            & Stream.fold (Fold.take 2 Fold.maximum)
    return $ fromJust r

    where

    count = 20

-- | All the streams queued on the channel are removed from the count of live
-- streams when they finish. The inner streams have zero, one and more elements
-- and end with a stop or a single continuation.
liveStreamsBalance :: (Async.Config -> Async.Config) -> IO ()
liveStreamsBalance cfg = do
    chan <- Async.newChannel cfg
    Async.toChannelK chan
        $ Async.chanConcatMapK cfg chan (Stream.toStreamK . inner)
        $ Stream.toStreamK (Stream.fromList [1 .. count])
    xs <- Stream.toList $ Async.fromChannel chan
    sort xs `shouldBe` sort (concatMap elems [1 .. count])
    readCounter (Async.liveStreams chan) `shouldReturn` 0

    where

    count = 60 :: Int

    elems i =
        case i `mod` 4 of
            0 -> []
            1 -> [i]
            2 -> [i]
            _ -> [i .. i + 9]

    inner i =
        case i `mod` 4 of
            0 -> Stream.nil
            1 -> Stream.fromPure i
            _ -> Stream.mapM return $ Stream.fromList $ elems i

-- | maxYields limits the number of elements yielded by a concurrent stream.
maxYieldsLimit :: (Async.Config -> Async.Config) -> IO ()
maxYieldsLimit cfg = do
    xs <- Stream.toList
        $ Async.parConcatMap
            (cfg . Async.maxThreads 1 . Async.maxYields (Just 4))
            Stream.fromList
            (Stream.fromList [[1, 2, 3], [4, 5, 6 :: Int]])
    length xs `shouldBe` 4

-- | Cleaning up a channel that is already cleaned up does nothing.
cleanupRepeated :: IO (Maybe ())
cleanupRepeated = do
    chan <- Async.newChannel id :: IO (Async.Channel IO Int)
    timeout 5000000 $ mapM_ (Async.cleanupChan chan) ["1", "2", "3", "4"]

main :: IO ()
main = hspec
  $ H.parallel
#ifdef COVERAGE_BUILD
  $ modifyMaxSuccess (const 10)
#endif
  $ describe moduleName $ do
        let transform = transformCombineFromList Stream.fromList sortEq

        it "maxYields" $ maxYieldsLimit id
        it "maxYields interleaved" $ maxYieldsLimit (Async.interleaved True)
        -- XXX The ordered channel drains the streams it put on the heap
        -- without checking the yield limit.
        it "maxYields ordered" $
            pendingWith "ordered streams can yield more than maxYields"
        it "maxYields eager" $ maxYieldsLimit (Async.eager True)

        it "channel cleanup can be repeated"
            $ cleanupRepeated `shouldReturn` Just ()

        describe "live stream count balances"
            $ makeSpec
                (opConfigs ++ [("interleaved", Async.interleaved True)])
                (\cfg -> it "parConcatMap" $ liveStreamsBalance cfg)

        prop "parBuffered" $
            transform
                (fmap (+2))
                (fmap (+1) . Async.parBuffered id . fmap (+1))

        asyncSpec $ prop "parSequence" . sequenceReplicate

        asyncSpec $
            prop "parMapM (+1)"
                . transform (fmap (+1))
                . (`Async.parMapM` (\x -> return (x + 1)))

        -- XXX Need to use eq instead of sortEq for ahead oeprations
        -- Binary append
        asyncSpec $
            let appWith cfg = Async.parList cfg [Stream.nil, Stream.nil]
            in prop1 "parList [] []" . cmp sortEq ([] :: [Int]) . appWith

        asyncSpec $
            let appWith cfg = Async.parList cfg [Stream.nil, Stream.fromPure 1]
            in prop1 "parList [] [1]" . cmp sortEq [1 :: Int] . appWith

        asyncSpec $
            let appWith cfg = Async.parList cfg [Stream.fromPure 1, Stream.nil]
            in prop1 "parList [1] []" . cmp sortEq [1 :: Int] . appWith

        asyncSpec $
            let appWith cfg =
                    Async.parList cfg [Stream.fromPure 0, Stream.fromPure 1]
            in prop1 "parList [0] [1]" . cmp sortEq [0, 1 :: Int] . appWith

        asyncSpec $
            let appWith cfg =
                    Async.parList
                        cfg [Stream.fromPure 0, Stream.nil, Stream.fromPure 1]
            in prop1 "parList [0] [] [1]" . cmp sortEq [0, 1 :: Int] . appWith

        asyncSpec $
            let appWith cfg =
                    Async.parTwo cfg
                        (Async.parTwo cfg
                            (Async.parTwo cfg
                                (Stream.fromPure 0) (Stream.fromPure 1))
                            (Stream.fromPure 2))
                        (Stream.fromPure 3)
            in prop1 "parTwo left associated"
                    . cmp sortEq [0, 1, 2, 3 :: Int] . appWith

        asyncSpec $
            let appWith cfg =
                    Async.parTwo cfg
                        (Stream.fromPure 0)
                        (Async.parTwo cfg
                            (Stream.fromPure 1)
                            (Async.parTwo cfg
                                (Stream.fromPure 2) (Stream.fromPure 3))
                        )
            in prop1 "parTwo right associated"
                    . cmp sortEq [0, 1, 2, 3 :: Int] . appWith

        asyncSpec $
            let leaf x y cfg =
                    Async.parTwo cfg (Stream.fromPure x)
                        (Stream.fromPure y)
                leaf11 cfg =
                    Async.parTwo cfg (leaf 0 1 cfg) $ leaf 2 (3 :: Int) cfg
                leaf12 cfg =
                    Async.parTwo cfg (leaf 4 5 cfg) $ leaf 6 7 cfg
                appWith cfg =
                    Async.parTwo cfg (leaf11 cfg) (leaf12 cfg)
            in prop1 "parTwo balanced"
                    . cmp sortEq [0, 1, 2, 3, 4, 5, 6,7] . appWith

        asyncSpec $
            let appWith cfg =
                    Async.parTwo cfg
                        (Stream.fromList [1,2,3,4,5 :: Int])
                        (Stream.fromList [6,7,8,9,10])
            in prop1 "parTwo" . cmp (==) [1,2,3,4,5,6,7,8,9,10] . appWith

        asyncSpec $
            let par2 cfg =
                    Async.parTwo
                        cfg
                        (Stream.fromPure 1)
                        (Stream.fromPure 2)
                s1 cfg =
                    Async.parCrossApply
                        cfg
                        (Stream.fromPure (,))
                        (par2 cfg)
                s2 cfg =
                    Async.parCrossApply
                        cfg
                        (s1 cfg)
                        (Stream.fromPure 3) :: Stream IO (Int, Int)
            in prop1
                "parCrossApply (async arg1)" . cmp (==) [(1, 3), (2, 3)] . s2

        asyncSpec $
            let par2 cfg =
                    Async.parTwo
                        cfg
                        (Stream.fromPure (2 :: Int))
                        (Stream.fromPure 3)
                s1 = Stream.fromPure (1 :: Int,)
                s2 cfg = Async.parCrossApply cfg s1 (par2 cfg)
            in prop1 "apply (async arg2)" . cmp (==) [(1, 2), (1, 3)] . s2

        -- concat
        asyncSpec $
            let stream cfg =
                    Async.parConcat cfg
                        $ fmap Stream.fromPure
                        $ Stream.fromList [1..100 :: Int]
            in prop1 "parConcat" . cmp sortEq [1..100] . stream

        asyncSpec $
            let f cfg =
                    forAll (choose (0, 100)) $ \n ->
                        transform
                            (concatMap (const [1..n]))
                            (Async.parConcatMap
                                cfg (const (Stream.fromList [1..n]))
                            )
             in prop "parConcatMap" . f

#ifdef DEVBUILD
        describe "Time ordering" $ timeOrdering (Async.parList id)
        describe "Filtering" $ do
            it "takeInterval" (testTakeInterval `shouldReturn` True)
#ifdef INCLUDE_FLAKY_TESTS
            it "dropInterval" (testDropInterval `shouldReturn` True)
#endif
#endif
        let async = Async.parTwo id
        describe "Exception propagation" $ exceptionPropagation async
        -- Ad-hoc tests
        it "takes n from stream of streams" $ takeCombined 2
        it "fromCallback" $ testFromCallback `shouldReturn` (50*101)
        it "interleaved streams share a small buffer"
            $ testInterleavedShare id `shouldReturn` True
        it "eager interleaved streams share a small buffer"
            $ testInterleavedShare (Stream.eager True) `shouldReturn` True
        it "eager streams start without waiting for the consumer"
            $ testEagerStart (Stream.eager True) `shouldReturn` 20
        it "eager interleaved streams start without waiting for the consumer"
            $ testEagerStart (Stream.eager True . Stream.interleaved True)
                `shouldReturn` 20
        it "eager streams run when one of them is blocked"
            $ testEagerBlocked `shouldReturn` True
        -- The check is not atomic, so allow a few more.
        it "ordered maxBuffer"
            $ testOrderedMaxBuffer (Stream.maxBuffer 10)
                >>= (`shouldSatisfy` (<= 20))
        it "ordered eager maxBuffer"
            $ testOrderedMaxBuffer (Stream.eager True . Stream.maxBuffer 10)
                >>= (`shouldSatisfy` (<= 20))
