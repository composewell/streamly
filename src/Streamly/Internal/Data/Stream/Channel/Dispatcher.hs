-- |
-- Module      : Streamly.Internal.Data.Stream.Channel.Dispatcher
-- Copyright   : (c) 2017 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
--
module Streamly.Internal.Data.Stream.Channel.Dispatcher
    (
    -- *** Worker Dispatching
    -- | Low level functions used to build readOutputQ and postProcess
    -- functions.
      forkWorker
    , dispatchWorker
    , dispatchWorkerPaced
    , dispatchAllWait
    , sendWorkerDelay
    , sendWorkerDelayPaced
    , startChannel -- XXX bootstrap?
    )
where

import Control.Concurrent (myThreadId, takeMVar, threadDelay, forkOS)
import Control.Exception (assert, catch, mask)
import Control.Monad (when, void)
import Control.Monad.IO.Class (MonadIO(liftIO))
import Data.Maybe (fromJust, fromMaybe)
import Data.IORef
    ( atomicModifyIORef', atomicWriteIORef, modifyIORef, newIORef, readIORef
    , writeIORef
    )
import Streamly.Internal.Control.ForkIO (rawForkIO)
import Streamly.Internal.Data.Atomics
    (incrCounter_, readCounter, storeLoadBarrier)
import Streamly.Internal.Data.Time.Clock (Clock(Monotonic), getTime)
import Streamly.Internal.Data.Time.Units
       (MicroSecond64(..), diffAbsTime64, fromRelTime64, toRelTime64)

import Streamly.Internal.Data.Channel.Dispatcher
import Streamly.Internal.Data.Channel.Types
import Streamly.Internal.Data.Channel.Worker
import Streamly.Internal.Data.Stream.Channel.Type

-------------------------------------------------------------------------------
-- Dispatching workers
-------------------------------------------------------------------------------

-- XXX The old code passed the action and exception handler inside this and
-- only did a fork here. When we passed the channel and added the workerCount
-- update under the mask, many concurrent benchmarks regressed, some
-- drastically improved as well. We did an experiment to directly put this fork
-- code in forkWorker and just push the worker count update inside the mask and
-- that itself caused the entire regression. Also the memory consumption in
-- ConcurrentEager.toNullAp benchmark doubled from 300MB to 600 MB So something
-- fishy going on here which needs to be investigated.
--
{-# INLINE doFork #-}
doFork :: Bool -> Channel m a -> Maybe WorkerInfo -> IO ()
doFork bound chan winfo =
    mask $ \restore -> do
            liftIO $ incrCounter_ 1 (workerCount chan)
            when (svarInspectMode chan)
                $ recordMaxWorkers (workerCount chan) (svarStats chan)
            let frk =
                    if bound
                    then forkOS
                    else rawForkIO
                act = do
                        r <- restore $ runWorkLoop chan winfo
                        case r of
                            Nothing -> return ()
                            -- The monad short-circuited in the worker, let
                            -- the consumer know, before the ChildStop event.
                            Just exit -> do
                                tid <- myThreadId
                                atomicModifyIORef' (earlyExits chan)
                                    (\xs -> ((tid, exit) : xs, ()))
                        stopWith winfo chan
            tid <- frk $ catch act (exceptionWith winfo chan)
            -- XXX Update the dispatcher-to-worker threadId map for debugging
            -- tid <- liftIO myThreadId
            -- liftIO $ putStrLn $ "Dispatcher thread: " ++ show tid
            registerThread chan tid

-- | Low level API to create a worker. Forks a thread which executes the
-- 'workLoop' of the channel. It does not fork only if the channel is stopped.
{-# NOINLINE forkWorker #-}
forkWorker ::
       Count -- ^ max yield limit for the worker
    -> Channel m a
    -> IO Bool -- ^ True if a worker was forked
forkWorker yieldMax sv = do
    -- This allocation matters when significant number of workers are being
    -- sent. We allocate it only when needed.
    --
    -- XXX WorkerInfo is required for maxYields to work even if rate control is
    -- not enabled.
    winfo <-
        case yieldRateInfo sv of
            Nothing -> return Nothing
            Just _ -> liftIO $ do
                cntRef <- newIORef 0
                t <- getTime Monotonic
                lat <- newIORef (0, t)
                return $ Just WorkerInfo
                    { workerYieldMax = yieldMax
                    , workerYieldCount = cntRef
                    , workerLatencyStart = lat
                    }

    stopping <- liftIO $ readIORef (channelStopping sv)
    if stopping
    then return False
    else liftIO (doFork False sv winfo) >> return True

-- | Determine the maximum number of workers required based on
-- 'maxWorkerLimit', 'remainingYields' and 'liveStreams'.
{-# INLINE getEffectiveWorkerLimit #-}
getEffectiveWorkerLimit :: Channel m a -> IO Limit
getEffectiveWorkerLimit sv = do
    limit1 <-
        case remainingYields sv of
            Nothing -> return workerLimit
            Just ref -> do
                n <- readIORef ref
                case yieldRateInfo sv of
                    Just _ -> return workerLimit
                    Nothing -> return $ limitTo n workerLimit
    n <- readCounter (liveStreams (streamCounts sv))
    return $ limitTo n limit1

    where

    workerLimit = maxWorkerLimit sv

    limitTo :: Integral n => n -> Limit -> Limit
    limitTo n Unlimited = Limited (fromIntegral n)
    limitTo n (Limited lim) = Limited $ min lim (fromIntegral n)

-- | 'True' if the number of active workers is below the limit from
-- 'getEffectiveWorkerLimit', so that one more worker can be dispatched.
{-# INLINE belowWorkerLimit #-}
belowWorkerLimit :: Int -> Channel m a -> IO Bool
belowWorkerLimit active sv = do
    -- Note that we may deadlock if the previous workers (tasks in the
    -- stream) wait/depend on the future workers (tasks in the stream)
    -- executing. In that case we should either configure the maxWorker
    -- count to higher or use parallel style instead of ahead or async
    -- style.
    limit <- getEffectiveWorkerLimit sv
    return
        $ case limit of
            Unlimited -> True
            -- Note that the use of remainingYields and workerCount is not
            -- atomic and the counts may even have changed between reading
            -- and using them here, so this is just approximate logic and
            -- we cannot rely on it for correctness. We may actually
            -- dispatch more workers than required.
            Limited lim -> fromIntegral lim > active

-- | 'True' if the output queue size, the reordering heap size and the number
-- of active workers add up to less than 'maxBufferLimit', so that one more
-- worker can be dispatched. This must be consistent with the check that an
-- ordered worker makes before taking work, otherwise we keep dispatching
-- workers which return without doing anything.
{-# INLINE belowBufferLimit #-}
belowBufferLimit :: Int -> Channel m a -> IO Bool
belowBufferLimit active sv = do
    let limit = maxBufferLimit sv
    case limit of
        Unlimited -> return True
        Limited lim -> do
            (_, n) <- liftIO $ readIORef (outputQueue sv)
            heapSize <- liftIO $ reorderHeapSize sv
            return $ fromIntegral lim > n + active + heapSize

-- | Higher level API to dispatch a worker, it uses 'forkWorker' to create a
-- worker.
--
-- Dispatches a worker only if all of the following are true:
--
-- * the channel has work to do
-- * max thread count is not reached
-- * max buffer limit is not reached
--
-- When there is work to do and no outstanding worker, a worker is not
-- dispatched only if the output queue has 'maxBuffer' or more events
-- pending.
--
-- In all other cases a worker is guaranteed to be dispatched.
--
dispatchWorker ::
       Count -- ^ max yield limit for the worker
    -> Channel m a
    -> IO Bool -- ^ can dispatch more workers
dispatchWorker yieldCount sv = do
    -- XXX in case of Ahead streams we should not send more than one worker
    -- when the work queue is done but heap is not done.
    --
    -- Yield count check may not be reliable unless there are no workers
    -- outsanding. If there are no outstanding workers, we are fine. But if
    -- there are outstanding workers, it may say that the limit is reached
    -- even if it is not. But that is fine too as there are outstanding
    -- workers and we cannot block forever in dispatchAllWait.
    --
    -- Note, an empty queue may not mean that the work is actually finished
    -- if there are workers active, because there may be a worker which has
    -- not yet queued the leftover work.
    queueEmpty <- isWorkQueueEmpty sv
    limitReached <-
        if queueEmpty
        then return False
        else yieldLimitReached sv
    -- This count may be more than actual until the sendStop events are
    -- processed.
    active <- readCounter $ workerCount sv
    when (active < 0) $ error "Bug: dispatchWorker active negative"
    if not queueEmpty && not limitReached
    then do
        -- There is definitely some work to pick, dispatch a worker if we can.

        -- The queue may become empty before the new worker starts, whether
        -- we check it here or not. A worker that finds the queue empty
        -- stops.
        --
        -- XXX for ahead streams shall we take the heap yields into account
        -- for controlling the dispatch? We should not dispatch if the heap
        -- has already got the limit covered.
        --
        -- When no worker is active and the output queue is empty, the limit
        -- checks below always pass, so 'dispatchAllWait' cannot wait forever
        -- with work left in the queue:
        --
        -- * 'maxThreads' and 'maxBuffer' are at least 1, a value of 0 sets
        -- the default limit.
        -- * 'reorderHeapSize' is 0. It is non-zero only when the stream next
        -- in the output sequence is not in the heap, and then an active
        -- worker is evaluating that stream. A worker that stops before
        -- finishing a stream puts the rest of the stream in the heap under
        -- its own sequence number, which is next in the output sequence.
        -- * The worker limit check is @lim > 0@ and the buffer limit check
        -- is @lim > n + active + heapSize = 0 + 0 + 0@.
        r <- belowWorkerLimit active sv
        if r
        then do
            r1 <- belowBufferLimit active sv
            if r1
            -- When the channel is stopping 'forkWorker' does not fork
            -- and returns False. If we return True, 'dispatchAllWait'
            -- keeps calling us without waiting for the doorbell.
            then forkWorker yieldCount sv
            else do
#ifdef DEBUG
                -- With no active worker the reorder heap must not count
                -- towards the limit, so only a full output queue can stop
                -- the dispatch. 'active' is read before the heap. If only
                -- the consumer dispatches, no worker can start in between.
                when (active <= 0) $ do
                    heapSize <- reorderHeapSize sv
                    assert (heapSize == 0) (return ())
#endif
                return False
        else return False
    else do
        -- There is no new work to pick at this moment, so there is no need to
        -- dispatch a worker.
        --
        -- If there is no active worker and the heap of an ordered stream has
        -- some buffered output left we need to dispatch a worker to clear it,
        -- otherwise it will never be cleared.
        when (active <= 0) $ do
            heapEmpty <- isReorderHeapEmpty sv
            when (not heapEmpty) $ void $ forkWorker 0 sv
        return False

-- XXX in case of ahead style stream we need to take the heap size into account
-- because we return the workers on the basis of that which causes a condition
-- where we keep dispatching and they keep returning. So we must have exactly
-- the same logic for not dispatching and for returning.

-- | Like 'dispatchWorker' but with rate control. The number of workers to be
-- dispatched are decided based on the target rate. Uses 'dispatchWorker' to
-- actually dispatch when required. It may block wait until there is time to
-- dispatch.
--
-- It guarantees that if there is no outstanding worker and there is work
-- pending then it dispatches a worker though it may block for some time before
-- it does that depending on the rate goal.
dispatchWorkerPaced ::
       Channel m a
    -> IO Bool -- ^ True means can dispatch more
dispatchWorkerPaced sv = do
    let yinfo = fromJust $ yieldRateInfo sv
    (svarYields, svarElapsed, wLatency) <- do
        now <- liftIO $ getTime Monotonic
        (yieldCount, baseTime, lat) <-
            liftIO
                $ collectLatency
                    (svarInspectMode sv) (svarStats sv) yinfo False
        let elapsed = fromRelTime64 $ diffAbsTime64 now baseTime
        let latency =
                if lat == 0
                then fromMaybe lat (workerBootstrapLatency yinfo)
                else lat

        return (yieldCount, elapsed, latency)

    if wLatency == 0
    -- Need to measure the latency with a single worker before we can perform
    -- any computation.
    then return False
    else do
        let workerLimit = maxWorkerLimit sv
        let targetLat = svarLatencyTarget yinfo
        let range = svarLatencyRange yinfo
        gainLoss <- liftIO $ readIORef (svarGainedLostYields yinfo)
        let work = estimateWorkers workerLimit svarYields gainLoss svarElapsed
                                   wLatency targetLat range

        -- XXX we need to take yieldLimit into account here. If we are at the
        -- end of the limit as well as the time, we should not be sleeping.
        -- If we are not actually planning to dispatch any more workers we need
        -- to take that in account.
        case work of
            BlockWait s -> do
                assert (s >= 0) (return ())
                -- XXX note that when we return from here we will block waiting
                -- for the result from the existing worker. If that takes too
                -- long we won't be able to send another worker until the
                -- result arrives.
                --
                -- Sleep only if there are no active workers and the
                -- outputQueue is empty, otherwise we will delay reading the
                -- pending output. Note we cannot use workerCount here as it is
                -- not a reliable way to ensure the outputQueue is empty. When
                -- workerCount is 0 we may still have a Stop event waiting in
                -- the outputQueue.
                done <- allThreadsDone (workerThreads sv)
                when done $ void $ do
                    let us = fromRelTime64 (toRelTime64 s) :: MicroSecond64
                    -- threadDelay takes an Int. On the JavaScript backend,
                    -- and other platforms with a 32-bit Int, a delay longer
                    -- than 35.8 minutes overflows. The delay is the time to
                    -- the next element, it is that long only when the rate
                    -- is lower than one element in 35.8 minutes.
                    liftIO $ threadDelay (fromIntegral us)
                    dispatchWorker 1 sv
                return False
            PartialWorker yields -> do
                assert (yields > 0) (return ())
                updateGainedLostYields yinfo yields

                done <- allThreadsDone (workerThreads sv)
                when done $ void $ dispatchWorker yields sv
                return False
            ManyWorkers netWorkers yields -> do
                assert (netWorkers >= 1) (return ())
                assert (yields >= 0) (return ())
                updateGainedLostYields yinfo yields

                -- XXX workerPollingInterval is also modified by the
                -- collectLatency call above. Need to reconcile the two.
                let periodRef = workerPollingInterval yinfo
                    ycnt = max 1 $ yields `div` fromIntegral netWorkers
                    period = min ycnt (fromIntegral magicMaxBuffer)

                old <- liftIO $ readIORef periodRef
                when (period < old) $
                    liftIO $ writeIORef periodRef period

                cnt <- liftIO $ readCounter $ workerCount sv
                if cnt < netWorkers
                then do
                    let total = netWorkers - cnt
                        batch = max 1 $ fromIntegral $
                                    minThreadDelay `div` targetLat
                    -- XXX stagger the workers over a period?
                    -- XXX cannot sleep, as that would mean we cannot process
                    -- the outputs. need to try a different mechanism to
                    -- stagger.
                    -- when (total > batch) $
                       -- liftIO $ threadDelay $ nanoToMicroSecs minThreadDelay
                    dispatchN (min total batch)
                else return False

    where

    -- If the absolute value of yields required is more than the svarRateBuffer
    -- then the amount beyond the rate buffer is added to the permanently lost
    -- or gained yields.
    updateGainedLostYields yinfo yields = do
        let buf = fromIntegral $ svarRateBuffer yinfo
        when (yields /= 0 && abs yields > buf) $ do
            let delta =
                   if yields > 0
                   then yields - buf
                   else yields + buf
            liftIO $ modifyIORef (svarGainedLostYields yinfo) (+ delta)

    dispatchN n =
        if n == 0
        then return True
        else do
            r <- dispatchWorker 0 sv
            if r
            then dispatchN (n - 1)
            else return False

-- | 'True' if 'dispatchWorker' cannot fork a worker for a stream added to the
-- work queue: the 'maxWorkerLimit' or the buffer limit is reached. A new
-- stream does not change these limits, whereas it raises the limit from
-- 'liveStreams'.
{-# INLINE isDispatchLimited #-}
isDispatchLimited :: Channel m a -> IO Bool
isDispatchLimited sv = do
    active <- readCounter (workerCount sv)
    case maxWorkerLimit sv of
        Limited lim | fromIntegral lim <= active -> return True
        _ -> not <$> belowBufferLimit active sv

-- | Dispatches as many workers as it can until output is seen in the event
-- queue of the channel. If the dispatcher function returns 'False' then no
-- more dispatches can be done. If no more dispatches are possible blocks until
-- output arrives in the event queue.
--
-- When this function returns we are sure that there is some output available.
--
-- Before we call this function we must ensure that there is either a pending
-- worker or pending work, otherwise it might block forever. If there is
-- pending work and no pending worker the dispatcher function must ensure that
-- it dispatches a worker.
--
{-# NOINLINE dispatchAllWait #-}
dispatchAllWait
    :: Bool -- ^ 'eager' option is on
    -> (Channel m a -> IO ()) -- ^ delay function
    -> (Channel m a -> IO Bool) -- ^ dispatcher function
    -> Channel m a
    -> IO ()
dispatchAllWait eagerEval delay dispatch sv = go

    where

    go = do

        -- Note that we are guaranteed to have at least one outstanding worker
        -- when we enter this function. So if we sleep we are guaranteed to be
        -- woken up by an outputDoorBell, when the worker exits.

        liftIO $ delay sv
        (_, n) <- liftIO $ readIORef (outputQueue sv)
        when (n <= 0 || eagerEval) $ do
            -- The queue may be empty temporarily if the worker has dequeued
            -- the work item but has not enqueued the remaining part yet. For
            -- the same reason, a worker may come back if it tries to dequeue
            -- and finds the queue empty, even though the whole work has not
            -- finished yet.

            -- If we find that the queue is empty, but it may be empty
            -- temporarily, when we checked it. If that's the case we might
            -- sleep indefinitely unless the active workers produce some
            -- output. We may deadlock specially if the otuput from the active
            -- workers depends on the future workers that we may never send.
            -- So in case the queue was temporarily empty set a flag to inform
            -- the enqueue to send us a doorbell.

            -- Note that this is just a best effort mechanism to avoid a
            -- deadlock. Deadlocks may still happen if for some weird reason
            -- the consuming computation shares an MVar or some other resource
            -- with the producing computation and gets blocked on that resource
            -- and therefore cannot do any pushworker to add more threads to
            -- the producer. In such cases the programmer should use a parallel
            -- style so that all the producers are scheduled immediately and
            -- unconditionally. We can also use a separate monitor thread to
            -- push workers instead of pushing them from the consumer, but then
            -- we are no longer using pull based concurrency rate adaptation.
            --
            -- XXX update this in the tutorial.
            --
            -- Having pending active workers does not mean that we are
            -- guaranteed to be woken up if we sleep. In case of Ahead streams,
            -- there may be queued items in the heap even though the
            -- outputQueue is empty, and we may have active workers which are
            -- deadlocked on those items to be processed by the consumer. We
            -- should either guarantee that any worker, before returning,
            -- clears the heap or we send a worker to clear it. Normally we
            -- always send a worker if no output is seen, but if the thread
            -- limit is reached or we are using pacing then we may not send a
            -- worker. See the concurrentApplication test in the tests, that
            -- test case requires at least one yield from the producer to not
            -- deadlock, if the last workers output is stuck in the heap then
            -- this test fails.  This problem can be extended to n threads when
            -- the consumer may depend on the evaluation of next n items in the
            -- producer stream.

            -- register for the outputDoorBell before we check the queue so
            -- that if we sleep because the queue was empty we are guaranteed
            -- to get a doorbell on the next enqueue.

            liftIO $ atomicWriteIORef (doorBellOnWorkQ sv) True
            liftIO storeLoadBarrier
            canDoMore <- dispatch sv

            -- XXX test for the case when we miss sending a worker when the
            -- worker count is more than 1500.
            --
            -- XXX Assert here that if the heap is not empty then there is at
            -- least one outstanding worker. Otherwise we could be sleeping
            -- forever.

            if canDoMore
            then go
            else do
                -- When a stream added to the work queue cannot get a worker,
                -- the ring for it would wake us up for nothing, so we do not
                -- ask for it. The running workers take the stream from the
                -- queue, and a worker that stops queues a ChildStop event,
                -- which wakes us up.
                limited <- isDispatchLimited sv
                when limited
                    $ atomicWriteIORef (doorBellOnWorkQ sv) False

                -- PERF: a faster consumer causes more OS context switches.
                -- It empties the output queue sooner and blocks here more
                -- often. At -N2 the blocked consumer's capability often goes
                -- to sleep, and the worker's doorbell has to wake it up with
                -- a system call. If a consumer change is slower at -N2 but
                -- not at -N1, check perf stat -e context-switches first.
                liftIO
                    $ withDiagMVar
                        (svarInspectMode sv)
                        (dumpChannel sv)
                        "dispatchAllWait: nothing to do"
                    $ takeMVar (outputDoorBell sv)
                (_, len) <- liftIO $ readIORef (outputQueue sv)
                if len <= 0
                then go
                else liftIO $ atomicWriteIORef (doorBellOnWorkQ sv) False

-- | Start the evaluation of the channel's work queue by kicking off a worker.
-- Note: Work queue must not be empty otherwise the worker will exit without
-- doing anything.
startChannel :: Channel m a -> IO ()
startChannel chan = do
    case yieldRateInfo chan of
        Nothing -> void $ forkWorker 0 chan
        Just yinfo  ->
            if svarLatencyTarget yinfo == maxBound
            then liftIO $ threadDelay maxBound
            else void $ forkWorker 1 chan

-- | Noop as of now.
sendWorkerDelayPaced :: Channel m a -> IO ()
sendWorkerDelayPaced _ = return ()

-- | Noop as of now.
sendWorkerDelay :: Channel m a -> IO ()
sendWorkerDelay _sv =
    -- XXX we need a better way to handle this than hardcoded delays. The
    -- delays may be different for different systems.
    -- If there is a usecase where this is required we can create a combinator
    -- to set it as a config in the state.
    {-
  do
    ncpu <- getNumCapabilities
    if ncpu <= 1
    then
        if (svarStyle sv == AheadVar)
        then threadDelay 100
        else threadDelay 25
    else
        if (svarStyle sv == AheadVar)
        then threadDelay 100
        else threadDelay 10
    -}
    return ()
