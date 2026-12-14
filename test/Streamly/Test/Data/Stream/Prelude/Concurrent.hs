-- The tests of the deprecated stopWhen option use it.
{-# OPTIONS_GHC -Wno-deprecations #-}

-- |
-- Module      : Streamly.Test.Data.Stream.Prelude.Concurrent
-- Copyright   : (c) 2020 Composewell Technologies
--
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Test.Data.Stream.Prelude.Concurrent (main) where

import Control.Concurrent
    ( forkIO, newChan, newEmptyMVar, putMVar, readChan, readMVar, takeMVar
    , threadDelay, writeChan)
import Control.Exception (ErrorCall, Exception, try)
import Control.Monad (replicateM, when)
import Control.Monad.Catch (throwM)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.Maybe (MaybeT(..))
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import Control.Monad.Trans.State.Strict (StateT, get, modify', put, runStateT)
import Data.Function ( (&) )
import Data.IORef
    (atomicModifyIORef', modifyIORef, newIORef, readIORef, writeIORef)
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
    readCounter (Async.liveStreams (Async.streamCounts chan)) `shouldReturn` 0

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

-- The streams that never end on their own must be ended by 'onStop', so we use
-- a timeout. The time is long enough to never expire otherwise.
toListTimeout :: Stream IO a -> IO (Maybe [a])
toListTimeout = timeout 10000000 . Stream.toList

-- Yields an element, signals that it has done so, and then never ends.
blocked :: a -> IO () -> Stream IO a
blocked x done =
    Stream.append
        (Stream.fromPure x)
        (Stream.fromEffect (done >> threadDelay maxBound >> return x))

-- | A stream other than the first one ends the channel, the elements generated
-- earlier are yielded.
onStopShutdown :: (Async.Config -> Async.Config) -> IO (Maybe [Int])
onStopShutdown cfg = do
    ready <- newEmptyMVar
    fmap sort <$> toListTimeout (Async.parListWith (Async.eager True . cfg)
        [ (id, blocked 1 (putMVar ready ()))
        , ( Async.onStop Async.Shutdown
          , Stream.fromEffect (takeMVar ready >> return 2)
          )
        ])

-- | Returns the elements yielded. The consumer blocks on the first element
-- until the buffer has the rest of the elements and the channel has been
-- stopped.
onStopBuffered :: Async.OnStop -> IO (Maybe [Int])
onStopBuffered action = do
    full <- newEmptyMVar
    toListTimeout
        $ Stream.mapM
            (\x -> do
                -- The other stream ends immediately after "full" is set
                _ <- readMVar full
                threadDelay 200000
                return x
            )
        $ Async.parListWith (Async.eager True)
            [ (id, blockedAfter full)
            , (Async.onStop action, Stream.before (readMVar full) Stream.nil)
            ]

    where

    blockedAfter full =
        Stream.append
            (Stream.fromList [1..9])
            (blocked 10 (putMVar full ()))

-- | One stream yields 10 elements and the consumer takes 30 ms per element.
-- Another stream stops the channel 20 ms after the first stream has yielded
-- all its elements, before the consumer has taken them. In interleaved mode
-- the first stream may take longer than 20 ms to yield all the elements, for
-- example on Windows where a 1 ms delay can take 15 ms, so the stopping stream
-- waits for it. The other 1000 streams take 1 ms each and end without an
-- element. With 'promptStop', no more of them must be started after the stop.
-- Without it they run until the consumer reaches the stop event, about 280 ms
-- later.
onStopNoMoreStreams ::
    (Async.Config -> Async.Config) -> Async.OnStop -> IO Bool
onStopNoMoreStreams f action = do
    count <- newIORef (0 :: Int)
    atStop <- newEmptyMVar
    yielded <- newEmptyMVar
    let incr = atomicModifyIORef' count (\n -> (n + 1, ()))
        noOutput = (id, Stream.before (threadDelay 1000 >> incr) Stream.nil)
        elems =
            Stream.append
                (Stream.fromList [1..10 :: Int])
                (Stream.nilM (putMVar yielded ()))
        stopper =
            ( Async.onStop action
            , Stream.before
                (readMVar yielded
                    >> threadDelay 20000
                    >> readIORef count
                    >>= putMVar atStop)
                Stream.nil
            )
        cfg = f . Async.promptStop True . Async.eager True . Async.maxThreads 3
    r <- toListTimeout
        $ Stream.mapM (\x -> threadDelay 30000 >> return x)
        $ Async.parListWith cfg
        $ (id, elems) : stopper : replicate 1000 noOutput
    -- Give the streams that were not stopped the time to run.
    threadDelay 50000
    n0 <- takeMVar atStop
    n <- readIORef count
    -- Each worker may finish the stream it is running when the channel stops.
    return $ r == Just [1..10] && n - n0 <= 3

-- | One stream yields an element every 1 ms and the consumer takes 10 ms per
-- element. Another stream stops the channel after 20 ms, before the consumer
-- has taken the elements. With 'promptStop' the first stream must stop at its
-- next yield. Without it the stream runs until the consumer reaches the stop
-- event, about 180 ms later.
onStopNextYield :: (Async.Config -> Async.Config) -> Async.OnStop -> IO Bool
onStopNextYield f action = do
    count <- newIORef (0 :: Int)
    atStop <- newEmptyMVar
    let incr = atomicModifyIORef' count (\n -> (n + 1, ()))
        endless =
            ( id
            , Stream.mapM (\x -> threadDelay 1000 >> incr >> return x)
                $ Stream.enumerateFrom (1 :: Int)
            )
        stopper =
            ( Async.onStop action
            , Stream.before
                (threadDelay 20000 >> readIORef count >>= putMVar atStop)
                Stream.nil
            )
        cfg = f . Async.promptStop True . Async.eager True
    r <- toListTimeout
        $ Stream.mapM (\x -> threadDelay 10000 >> return x)
        $ Async.parListWith cfg [endless, stopper]
    -- Give the stream the time to run if it was not stopped.
    threadDelay 50000
    n0 <- takeMVar atStop
    n <- readIORef count
    -- The element being generated at the stop may complete, and one more may
    -- start before the stop takes effect.
    return $ case r of
        Just xs -> xs == [1..length xs] && n - n0 <= 2
        Nothing -> False

-- | The streams that do not specify onStop use the stopWhen option.
onStopDefault :: Async.StopWhen -> Bool -> IO (Maybe [Int])
onStopDefault cond firstEnds = do
    ready <- newEmptyMVar
    let endless = (id, blocked 1 (putMVar ready ()))
        ending = (id, Stream.fromEffect (takeMVar ready >> return 2))
    fmap sort <$> toListTimeout
        (Async.parListWith
            (Async.eager True . Async.stopWhen cond)
            (if firstEnds then [ending, endless] else [endless, ending]))

-- | The stream that ends the channel does not do so if it raises an exception.
onStopException :: Async.OnStop -> IO (Maybe (Either ExampleException [Int]))
onStopException action =
    timeout 10000000 $ try $ Stream.toList $ Async.parListWith
        (Async.eager True)
        [ (id, blocked 1 (return ()))
        , (Async.onStop action, Stream.fromEffect (throwM (ExampleException "E")))
        ]

-- | An auxiliary stream that never ends, the other streams have zero, one, or
-- more elements, and end with a stop or a single continuation. Auxiliary
-- streams that end are present as well. The elements of the auxiliary streams
-- are 0.
auxiliaryStreams ::
    (Async.Config -> Async.Config) -> Bool -> Int -> IO (Maybe [Int])
auxiliaryStreams cfg isLast count =
    timeout 10000000
        $ sort . filter (> 0)
            <$> Stream.toList
                (Async.parListWith
                    cfg
                    (if isLast then mains ++ [endless] else endless : mains))

    where

    aux = Async.auxiliary True

    endless = (aux, Stream.mapM f (Stream.repeat 0))

    f x = threadDelay 100 >> return x

    mains = concatMap inner [1..count]

    inner i =
        case i `mod` 5 of
            0 -> [(id, Stream.nil)]
            1 -> [(id, Stream.fromPure i)]
            2 -> [(id, Stream.mapM f (Stream.fromPure i))]
            3 -> [(id, Stream.fromList [i, i]), (aux, Stream.fromPure 0)]
            _ -> [(aux, Stream.nil), (id, Stream.mapM f (Stream.fromPure i))]

auxiliaryExpected :: Int -> [Int]
auxiliaryExpected count = concatMap f [1..count]

    where

    f i =
        case i `mod` 5 of
            0 -> []
            3 -> [i, i]
            _ -> [i]

-- | Ends when the input ends.
onlyAuxiliary :: (Async.Config -> Async.Config) -> IO (Maybe ())
onlyAuxiliary cfg =
    timeout 10000000
        $ Stream.fold Fold.drain
        $ Async.parListWith cfg
            [ (Async.auxiliary True, Stream.repeatM (threadDelay 100))
            , (Async.auxiliary True, Stream.repeatM (threadDelay 100))
            ]

-- | An auxiliary stream on a channel created without 'allowAuxiliary' raises
-- an exception.
auxiliaryNotAllowed :: IO (Maybe Bool)
auxiliaryNotAllowed =
    timeout 10000000 $ do
        r <- try $ do
            chan <- Async.newChannel id
            Async.toChannelK chan
                $ Async.chanConcatMapWithK
                    id chan (const (Async.auxiliary True)) gen
                $ Stream.toStreamK (Stream.fromList [1 .. 3 :: Int])
            Stream.toList $ Async.fromChannel chan
        return $ case r of
            Left (_ :: ErrorCall) -> True
            Right _ -> False

    where

    gen = Stream.toStreamK . Stream.fromPure

-- | 'allowAuxiliary False' turns the option off in 'parListWith', so an
-- auxiliary stream raises an exception.
auxiliaryTurnedOff :: IO (Maybe Bool)
auxiliaryTurnedOff =
    timeout 10000000 $ do
        r <- try
            $ Stream.fold Fold.drain
            $ Async.parListWith (Async.allowAuxiliary False)
                [ (id, Stream.fromList [1 .. 3 :: Int])
                , (Async.auxiliary True, Stream.fromList [4 .. 6])
                ]
        return $ case r of
            Left (_ :: ErrorCall) -> True
            Right _ -> False

-- | Streams are added to a queue while the output is being consumed. The
-- output does not end when there are no streams.
streamQueue :: IO (Maybe ([Int], Int))
streamQueue = timeout 10000000 $ do
    q <- newChan
    n <- newIORef 0
    let next _ = fmap (\x -> (x, ())) <$> readChan q
        add = writeChan q . Just . (id,)
        out =
            Async.parConcatMapWith
                (Async.eager True . Async.interleaved True)
                fst
                snd
                (Stream.unfoldrM next ())
    _ <- forkIO $ do
        add (Stream.fromPure 1)
        threadDelay 50000
        modifyIORef n (+ 1)
        add (Stream.fromList [2, 3])
        threadDelay 50000
        modifyIORef n (+ 1)
        add (Stream.mapM (\x -> threadDelay 50000 >> return x)
                (Stream.fromPure 4))
        writeChan q Nothing
    xs <- Stream.toList out
    (xs,) <$> readIORef n

-------------------------------------------------------------------------------
-- Monad state
-------------------------------------------------------------------------------

-- Other than ReaderT, the monads used here have no MonadUnliftIO instance,
-- these tests do not compile with the internal-use-unliftio flag of streamly.

-- | The actions of the stream can read the monad state of the consumer.
readerStateIsRead ::
       (Stream (ReaderT Int IO) Int -> Stream (ReaderT Int IO) Int) -> IO ()
readerStateIsRead f = do
    r <- timeout 10000000
            $ flip runReaderT 42
            $ Stream.fold Fold.toList
            $ f
            $ Stream.fromList [1 .. 100]
    r `shouldBe` Just (replicate 100 42)

-- | The actions of the stream can read the monad state of the consumer, as it
-- was when the evaluation of the stream started. By design, the changes they
-- make to the state are not passed to the consumer, nor to the other actions.
stateIsReadOnly ::
       (Stream (StateT Int IO) Int -> Stream (StateT Int IO) Int) -> IO ()
stateIsReadOnly f = do
    r <- timeout 10000000
            $ flip runStateT 0
            $ do
                put 42
                Stream.fold Fold.toList $ f $ Stream.fromList [1 .. 100]
    r `shouldBe` Just (replicate 100 43, 42)

monadState :: Spec
monadState = do
    let configs =
            [ ("default", id)
            , ("ordered", Async.ordered True)
            , ("interleaved", Async.interleaved True)
            , ("eager", Async.eager True)
            , ("maxThreads 1", Async.maxThreads 1)
            , ("maxBuffer 1", Async.maxBuffer 1)
            ]
    mapM_
        (\(name, cfg) -> do
            it ("parMapM " ++ name ++ ", ReaderT state is read")
                $ readerStateIsRead (Async.parMapM cfg (const ask))
            it ("parBuffered " ++ name ++ ", ReaderT state is read")
                $ readerStateIsRead
                    (Async.parBuffered cfg . Stream.mapM (const ask))
            it ("parConcatMap " ++ name ++ ", ReaderT state is read")
                $ readerStateIsRead
                    (Async.parConcatMap cfg (const (Stream.fromEffect ask)))
            it ("parMapM " ++ name ++ ", StateT state is read-only")
                $ stateIsReadOnly
                    (Async.parMapM cfg (const (modify' (+ 1) >> get)))
            it ("parConcatMap " ++ name ++ ", StateT state is read-only")
                $ stateIsReadOnly
                    (Async.parConcatMap cfg
                        (const (Stream.fromEffect (modify' (+ 1) >> get))))
        )
        configs

-- | The action fails for the element 50 of 100.
failAt50 :: Int -> ExceptT String IO Int
failAt50 x = if x == 50 then throwE "failed at 50" else return x

-- | When an action of the stream short-circuits the monad in a worker, the
-- consumer short-circuits in the same way, and does not wait forever.
exceptTFails ::
       (Stream (ExceptT String IO) Int -> Stream (ExceptT String IO) Int)
    -> IO ()
exceptTFails f = do
    r <- timeout 10000000
            $ runExceptT
            $ Stream.fold Fold.drain
            $ f
            $ Stream.fromList [1 .. 100]
    r `shouldBe` Just (Left "failed at 50")

-- | When no action short-circuits, the stream is not affected.
exceptTSucceeds ::
       (Stream (ExceptT String IO) Int -> Stream (ExceptT String IO) Int)
    -> IO ()
exceptTSucceeds f = do
    r <- timeout 10000000
            $ runExceptT
            $ Stream.fold Fold.toList
            $ f
            $ Stream.fromList [1 .. 100]
    fmap (fmap sort) r `shouldBe` Just (Right [1 .. 100])

maybeTFails :: IO ()
maybeTFails = do
    r <- timeout 10000000
            $ runMaybeT
            $ Stream.fold Fold.drain
            $ Async.parMapM id
                (\x -> if x == 50 then MaybeT (return Nothing) else return x)
            $ Stream.fromList [1 .. 100 :: Int]
    r `shouldBe` Just Nothing

shortCircuit :: Spec
shortCircuit = do
    let configs =
            [ ("default", id)
            , ("ordered", Async.ordered True)
            , ("interleaved", Async.interleaved True)
            , ("eager", Async.eager True)
            , ("maxThreads 1", Async.maxThreads 1)
            , ("maxBuffer 1", Async.maxBuffer 1)
            ]
    mapM_
        (\(name, cfg) -> do
            it ("parMapM " ++ name ++ ", ExceptT fails")
                $ exceptTFails (Async.parMapM cfg failAt50)
            it ("parMapM " ++ name ++ ", ExceptT succeeds")
                $ exceptTSucceeds (Async.parMapM cfg return)
            it ("parBuffered " ++ name ++ ", ExceptT fails")
                $ exceptTFails (Async.parBuffered cfg . Stream.mapM failAt50)
            it ("parConcatMap " ++ name ++ ", ExceptT fails")
                $ exceptTFails
                    (Async.parConcatMap cfg (Stream.fromEffect . failAt50))
        )
        configs
    it "parList, ExceptT fails"
        $ exceptTFails
            (\s -> Async.parList id [Stream.mapM failAt50 s, s])
    it "parMapM, MaybeT fails" maybeTFails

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

        describe "per stream config" $ do
            asyncSpec $
                let f cfg =
                        Async.parConcatMapWith cfg (const id) Stream.fromList
                            . Stream.fromList
                 in \cfg -> it "parConcatMapWith" $
                        (sort <$> Stream.toList (f cfg [[1..10], [], [11]]))
                            `shouldReturn` [1..11 :: Int]
            it "Shutdown" $ onStopShutdown id `shouldReturn` Just [1,2]
            it "Shutdown maxBuffer 2"
                $ onStopShutdown (Async.maxBuffer 2) `shouldReturn` Just [1,2]
            it "Shutdown interleaved"
                $ onStopShutdown (Async.interleaved True)
                    `shouldReturn` Just [1,2]
            it "Shutdown yields the buffer"
                $ onStopBuffered Async.Shutdown `shouldReturn` Just [1..10]
            it "Abort yields the buffer"
                $ onStopBuffered Async.Abort `shouldReturn` Just [1..10]
            describe "promptStop" $ makeSpec
                [ ("default", id)
                , ("interleaved", Async.interleaved True)
                , ("ordered", Async.ordered True)
                ] $ \f -> do
                it "Shutdown starts no more streams"
                    $ onStopNoMoreStreams f Async.Shutdown `shouldReturn` True
                it "Abort starts no more streams"
                    $ onStopNoMoreStreams f Async.Abort `shouldReturn` True
                it "Shutdown stops at the next yield"
                    $ onStopNextYield f Async.Shutdown `shouldReturn` True
                it "Abort stops at the next yield"
                    $ onStopNextYield f Async.Abort `shouldReturn` True
            it "FirstStops by default"
                $ onStopDefault Async.FirstStops True
                    `shouldReturn` Just [1,2]
            it "AnyStops by default"
                $ onStopDefault Async.AnyStops False
                    `shouldReturn` Just [1,2]
            it "Shutdown with exception"
                $ onStopException Async.Shutdown
                    `shouldReturn` Just (Left (ExampleException "E"))
            it "Abort with exception"
                $ onStopException Async.Abort
                    `shouldReturn` Just (Left (ExampleException "E"))

        describe "auxiliary streams" $ do
            let check name cfg isLast n =
                    it name
                        $ auxiliaryStreams cfg isLast n
                            `shouldReturn` Just (auxiliaryExpected n)
                eager = Async.eager True
                configs =
                    [ ("eager", eager)
                    , ("eager interleaved maxBuffer 1"
                      , eager . Async.interleaved True . Async.maxBuffer 1
                      )
                    , ("interleaved", Async.interleaved True)
                    , ("interleaved maxThreads 1"
                      , Async.interleaved True . Async.maxThreads 1
                      )
                    , ("default", id)
                    , ("rate", Async.avgRate 100000)
                    ]
            makeSpec configs $ \cfg -> do
                check "endless first" cfg False 50
                check "endless last" cfg True 50
                check "endless only" cfg True 0
                it "only auxiliary streams"
                    $ onlyAuxiliary cfg `shouldReturn` Just ()
            it "auxiliary without allowAuxiliary"
                $ auxiliaryNotAllowed `shouldReturn` Just True
            it "auxiliary with allowAuxiliary False"
                $ auxiliaryTurnedOff `shouldReturn` Just True

        it "queue of streams"
            $ streamQueue `shouldReturn` Just ([1,2,3,4], 2)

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
        describe "Monad state" monadState
        describe "Short-circuiting monads" shortCircuit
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
