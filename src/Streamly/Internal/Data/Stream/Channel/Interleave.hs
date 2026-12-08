-- |
-- Module      : Streamly.Internal.Data.Stream.Channel.Interleave
-- Copyright   : (c) 2017 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Internal.Data.Stream.Channel.Interleave
    (
      newInterleaveChannel
    )
where

#include "inline.hs"

import Control.Concurrent (myThreadId)
import Control.Concurrent.MVar (newEmptyMVar, newMVar)
import Control.Monad (when, void)
import Control.Monad.IO.Class (MonadIO(liftIO))
#if defined(javascript_HOST_ARCH)
import Streamly.Internal.Data.LinkedQueue (LinkedQueue, newQ, nullQ, tryPopR, pushL)
#else
import Data.Concurrent.Queue.MichaelScott (LinkedQueue, newQ, nullQ, tryPopR, pushL)
#endif
import Data.IORef (newIORef, readIORef)
import Streamly.Internal.Control.Concurrent
    (MonadRunInIO, MonadAsync, RunInIO(..), askRunInIO, restoreM)
import Streamly.Internal.Data.Atomics (newCounter)
import Streamly.Internal.Data.Channel.Dispatcher
    (addThread, delThread, modifyThread)

import qualified Data.Set as Set
import qualified Streamly.Internal.Data.StreamK as K

import Streamly.Internal.Data.Channel.Types
import Streamly.Internal.Data.Stream.Channel.Consumer
import Streamly.Internal.Data.Stream.Channel.Dispatcher (dispatchWorker)
import Streamly.Internal.Data.Stream.Channel.Type hiding (OnStop(..))

------------------------------------------------------------------------------
-- Creating a channel
------------------------------------------------------------------------------

data WorkerStatus = Continue | Suspend

-- XXX This is not strictly round-robin as the streams that are faster may
-- yield more elements than the ones that are slower. Also, when streams
-- suspend due to buffer getting full they get added to the queue in a random
-- order. Document this under interleaved config option or fix it.

{-# INLINE enqueueFIFO #-}
enqueueFIFO ::
       Channel m a
    -> LinkedQueue (RunInIO m, K.StreamK m a)
    -> (RunInIO m, K.StreamK m a)
    -> IO ()
enqueueFIFO sv q m = do
    pushL q m
    ringDoorBell (doorBellOnWorkQ sv) (outputDoorBell sv)

-- The stream is queued at the end of the work queue after each element and the
-- worker picks the next stream from the queue.
{-# INLINE workLoopFIFO #-}
workLoopFIFO
    :: MonadRunInIO m
    => LinkedQueue (RunInIO m, K.StreamK m a)
    -> Channel m a
    -> Maybe WorkerInfo
    -> m ()
workLoopFIFO q sv winfo = run

    where

    stop = liftIO (streamStopped sv) >> return Continue

    run = do
        work <- liftIO $ tryPopR q
        case work of
            Nothing -> return ()
            Just (RunInIO runin, m) -> do
                r <- liftIO
                        $ runin
                        $ K.foldStreamShared
                            undefined yieldk single stop m
                res <- restoreM r
                case res of
                    Continue -> run
                    Suspend -> return ()

    single a = do
        res <- liftIO $ streamStoppedWith sv (yieldWith winfo sv a)
        return $ if res then Continue else Suspend

    -- XXX in general we would like to yield "n" elements from a single stream
    -- before moving on to the next. Single element granularity could be too
    -- expensive in certain cases. Similarly, we can use time limit for
    -- yielding.
    yieldk a r = do
        res <- liftIO $ yieldWith winfo sv a
        if res
        then do
            -- If the queue is empty there is no other stream to switch to,
            -- so continue evaluating this one.
            --
            -- XXX With this check the monadic benchmarks in
            -- ConcurrentInterleaved are 3-6% slower and allocate about 7%
            -- more. The cost is not in nullQ: an opaque False in place of
            -- nullQ costs the same. INLINE on requeue does not help, and
            -- splitting yieldk into a non-recursive step and a recursive
            -- loop makes it worse. Worker dispatch counts do not change. A
            -- standalone program with the same monadAp code does not show
            -- the extra allocation. The cause is not known yet.
            qEmpty <- liftIO $ nullQ q
            if qEmpty
            then K.foldStreamShared undefined yieldk single stop r
            else requeue r >> return Continue
        -- The buffer is full, queue the stream and stop.
        else requeue r >> return Suspend

    requeue r = do
        runInIO <- askRunInIO
        liftIO $ enqueueFIFO sv q (runInIO, r)

-- | Like 'workLoopFIFO' but with a yield limit.
{-# INLINE workLoopFIFOLimited #-}
workLoopFIFOLimited
    :: forall m a. MonadRunInIO m
    => LinkedQueue (RunInIO m, K.StreamK m a)
    -> Channel m a
    -> Maybe WorkerInfo
    -> m ()
workLoopFIFOLimited q sv winfo = run

    where

    incrContinue = do
        liftIO $ streamStopped sv
        liftIO (incrementYieldLimit (remainingYields sv)) >> return Continue

    run = do
        work <- liftIO $ tryPopR q
        case work of
            Nothing -> return ()
            Just (RunInIO runin, m) -> do
                yieldLimitOk <-
                    liftIO $ decrementYieldLimit (remainingYields sv)
                if yieldLimitOk
                then do
                    r <- liftIO
                            $ runin
                            $ K.foldStreamShared
                                undefined yieldk single incrContinue m
                    res <- restoreM r
                    case res of
                        Continue -> run
                        Suspend -> return ()
                else liftIO $ do
                    enqueueFIFO sv q (RunInIO runin, m)
                    incrementYieldLimit (remainingYields sv)

    single a = do
        res <- liftIO $ streamStoppedWith sv (yieldWith winfo sv a)
        return $ if res then Continue else Suspend

    yieldk a r = do
        res <- liftIO $ yieldWith winfo sv a
        if res
        then do
            -- See the comment in workLoopFIFO.
            qEmpty <- liftIO $ nullQ q
            if qEmpty
            then do
                yieldLimitOk <-
                    liftIO $ decrementYieldLimit (remainingYields sv)
                if yieldLimitOk
                then K.foldStreamShared undefined yieldk single incrContinue r
                else do
                    liftIO $ incrementYieldLimit (remainingYields sv)
                    requeue r >> return Suspend
            -- The yield limit for the rest of the stream is decremented when
            -- it is dequeued in "run", not here.
            else requeue r >> return Continue
        -- The buffer is full, queue the stream and stop.
        else requeue r >> return Suspend

    requeue r = do
        runInIO <- askRunInIO
        liftIO $ enqueueFIFO sv q (runInIO, r)

-------------------------------------------------------------------------------
-- SVar creation
-------------------------------------------------------------------------------

-- XXX we have this function in this file because passing runStreamLIFO as a
-- function argument to this function results in a perf degradation of more
-- than 10%.  Need to investigate what the root cause is.
-- Interestingly, the same thing does not make any difference for Ahead.
getFifoSVar :: forall m a. MonadRunInIO m =>
    RunInIO m -> Config -> IO (Channel m a)
getFifoSVar mrun cfg = do
    outQ    <- newIORef ([], 0)
    outQMv  <- newEmptyMVar
    active  <- newCounter 0
    live    <- newCounter 0
    wfw     <- newIORef False
    running <- newIORef Set.empty
    q       <- newQ
    yl      <- case getYieldLimit cfg of
                Nothing -> return Nothing
                Just x -> Just <$> newIORef x
    stoppingRef <- newIORef False
    stoppedMVar <- newMVar False
    mainCount <-
        if getAllowAuxiliary cfg
        then Just <$> newCounter 0
        else return Nothing
    rateInfo <- newRateInfo cfg

    stats <- newSVarStats
    tid <- myThreadId

    let isWorkFinished _ = nullQ q
    let isWorkFinishedLimited sv = do
            yieldsDone <-
                    case remainingYields sv of
                        Just ref -> do
                            n <- readIORef ref
                            return (n <= 0)
                        Nothing -> return False
            qEmpty <- nullQ q
            return $ qEmpty || yieldsDone

    let eagerEval = getEagerDispatch cfg

    let getSVar :: Channel m a
            -> (Channel m a -> m [ChildEvent a])
            -> (Channel m a -> m Bool)
            -> (Channel m a -> IO Bool)
            -> (LinkedQueue (RunInIO m, K.StreamK m a)
                -> Channel m a
                -> Maybe WorkerInfo
                -> m())
            -> Channel m a
        getSVar sv readOutput postProc workDone wloop = Channel
            { yieldTarget = YieldTarget
                { ytMaxBuffer = getMaxBuffer cfg
                , ytMaxWorkers = min (getMaxThreads cfg) (getMaxBuffer cfg)
                , ytWorkerCount = active
                , ytOutputQueue = outQ
                , ytDoorBell = outQMv
                }
            , remainingYields  = yl
            , yieldRateInfo    = rateInfo
            , readOutputQ      = readOutput sv
            , postProcess      = postProc sv
            , workerThreads    = running
            , workLoop         = wloop q sv
            , channelStopping   = stoppingRef
            , channelStopped   = stoppedMVar
            , enqueue          = \m -> do
                incrLiveStreams sv
                enqueueFIFO sv q m
            , eagerDispatch    =
                when eagerEval $ liftIO $ void $ dispatchWorker 0 sv
            , isWorkDone       = workDone sv
            , hasQueuedWork    = not <$> workDone sv
            , reorderHeapSize  = return 0
            , doorBellOnWorkQ  = wfw
            , svarMrun         = mrun
            , streamCounts     = StreamCounts
                { liveStreams = live
                , mainStreams = mainCount
                , stopMain = stopWithEvent sv ChildStopChannel
                }
            -- addThread/delThread are not safe in eager mode: workers also
            -- dispatch workers, so the delThread for a worker can run before
            -- its addThread, leaving the stopped worker in the set. See
            -- modifyThread.
            , registerThread   =
                if eagerEval
                then modifyThread running outQMv
                else addThread running
            , deregisterThread =
                if eagerEval
                then modifyThread running outQMv
                else delThread running
            , workerStopMVar   = undefined
            , svarRef          = Nothing
            , svarInspectMode  = getInspectMode cfg
            , svarCreator      = tid
            , svarStats        = stats
            }

    let sv =
            case getStreamRate cfg of
                Nothing ->
                    case getYieldLimit cfg of
                        Nothing -> getSVar sv (readOutputQBounded eagerEval)
                                              postProcessBounded
                                              isWorkFinished
                                              workLoopFIFO
                        Just _  -> getSVar sv (readOutputQBounded eagerEval)
                                              postProcessBounded
                                              isWorkFinishedLimited
                                              workLoopFIFOLimited
                Just _  ->
                    case getYieldLimit cfg of
                        Nothing -> getSVar sv readOutputQPaced
                                              postProcessPaced
                                              isWorkFinished
                                              workLoopFIFO
                        Just _  -> getSVar sv readOutputQPaced
                                              postProcessPaced
                                              isWorkFinishedLimited
                                              workLoopFIFOLimited
     in return sv

-- XXX GHC: If instead of MonadAsync we use (MonadIO m, MonadBaseControl IO m)
-- constraint we get a 2x perf regression. Need to look into that.

-- The INLINABLE pragma is active only in phase 0, so that the SPECIALIZE rule
-- is tried first. Otherwise GHC 9.14 may inline newInterleaveChannel at a call
-- site with a known modifier function, and call the unspecialized
-- getFifoSVar with dictionaries, which makes the stream evaluation 2x
-- slower.

-- | Create a new 'interleaved' style concurrent stream evaluation channel. The
-- monad state used to run the stream actions is taken from the call site of
-- newInterleaveChannel.
--
-- This is a low level API, use newChannel instead.
{-# INLINABLE [0] newInterleaveChannel #-}
{-# SPECIALIZE newInterleaveChannel :: (Config -> Config) -> IO (Channel IO a) #-}
newInterleaveChannel :: MonadAsync m =>
    (Config -> Config) -> m (Channel m a)
newInterleaveChannel modifier = do
    mrun <- askRunInIO
    liftIO $ getFifoSVar mrun (modifier defaultConfig)
