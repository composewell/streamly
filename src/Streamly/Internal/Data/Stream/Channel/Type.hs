-- |
-- Module      : Streamly.Internal.Data.Stream.Channel.Type
-- Copyright   : (c) 2017 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Internal.Data.Stream.Channel.Type
    (
    -- ** Type
      Channel(..)
    , StreamCounts(..)
    , YieldTarget(..)
    , maxBufferLimit
    , maxWorkerLimit
    , workerCount
    , outputQueue
    , outputDoorBell

    -- ** Configuration
    , Config

    -- *** Default config
    , defaultConfig

    -- *** Limits
    , maxThreads
    , maxBuffer
    , maxYields

    -- *** Rate Control
    , Rate(..)
    , newRateInfo
    , rate
    , avgRate
    , minRate
    , maxRate
    , constRate

    -- *** Stop behavior
    , promptStop

    -- *** Scheduling behavior
    , eager
    , ordered
    , interleaved
    , boundThreads
    , allowAuxiliary

    -- *** Diagnostics
    , inspect

    -- *** Resource management
    , useAcquire
    , clearAcquire
    , setCleanup

    -- ** Stream Configuration
    , StreamConfig
    , defaultStreamConfig
    , OnStop (..)
    , onStop
    , getOnStop
    , auxiliary
    , getAuxiliary

    -- *** Get config
    , getMaxBuffer
    , getMaxThreads
    , getYieldLimit
    , getInspectMode
    , getStreamRate
    , getEagerDispatch
    , getOrdered
    , StopCondition (..)
    , getStopCondition
    , getInterleaved
    , getAllowAuxiliary
    , getCleanup

    -- ** Sending Worker Events
    , yieldWith
    , stopWith
    , exceptionWith
    , shutdown
    , abort
    , stopWithEvent

    -- ** Work Status
    , yieldLimitReached
    , isWorkDone

    -- ** Counting Streams
    , incrLiveStreams
    , decrLiveStreams
    , decrMainStreams
    , streamStoppedWith
    , streamStopped
    , startAuxiliary
    , endAuxiliary

    -- ** Cleanup
    , channelDone
    , cleanupChan
    , runWorkLoopWith
    , takeEarlyExit
    , cleanupChanAsync

    -- ** Diagnostics
    , dumpChannel

    -- * Deprecated
    , StopWhen (..)
    , stopWhen
    )
where

import Control.Concurrent (ThreadId, forkIO, throwTo, takeMVar)
import Control.Concurrent.MVar (MVar, modifyMVar_)
import Control.Exception (SomeException(..))
import Control.Monad (unless, void, when)
import Control.Monad.IO.Class (MonadIO(..))
import Data.Int (Int64)
import Data.IORef
    ( IORef, newIORef, atomicModifyIORef', atomicWriteIORef, readIORef
    , writeIORef
    )
import Data.List (intersperse)
import Data.Set (Set)
import Streamly.Internal.Control.Concurrent
    (MonadRunInIO, RunInIO(..), restoreM)
import Streamly.Internal.Data.Atomics
    ( Counter, atomicModifyIORefCAS, incrCounter, incrCounter_
    , readCounter)
import Streamly.Internal.Data.Channel.Dispatcher (dumpSVarStats)
import Streamly.Internal.Data.Channel.Worker
    (sendYield, sendStop, sendEvent, sendException)
import Streamly.Internal.Data.StreamK (StreamK)
import Streamly.Internal.Control.Exception
    (AcquireIO(..), Priority(..), registerWith)
import Streamly.Internal.Data.Time.Clock (Clock(Monotonic), getTime)
import Streamly.Internal.Data.Time.Units (NanoSecond64(..))
import System.Mem (performMajorGC)

import qualified Data.Set as Set

import Streamly.Internal.Data.Channel.Types

-- IMPORTANT NOTE: we cannot update the SVar after generating it as we have
-- references to the original SVar stored in several functions which will keep
-- pointing to the original data and the new updates won't reflect there.
-- Any updateable parts must be kept in mutable references (IORef).

-- XXX Since we have stream specific channels now, we can remove functions like
-- enqueue, readOuputQ, postProcess, workLoop etc from this.

-- XXX Add an option in channel for minthreads.
-- dispatch tail worker from the worker itself up to min threads or based on
-- pace data. min threads can be increased dynamically by the event loop.
-- for eager minthreads = maxthreads

-- | The counts of the streams in a channel, used by the workers when a stream
-- stops. The counters are in one field of 'Channel', so that a closure that
-- updates them when a stream stops captures only this field.
data StreamCounts = StreamCounts
    {
    -- | Number of streams queued by 'enqueue' that have not finished yet. A
    -- stream suspended and put back on the work queue is counted until it
    -- finishes. A stream is evaluated by only one worker at a time, therefore,
    -- the dispatcher does not dispatch more workers than this number.
    --
    -- [LOCKING] Updated by the thread that enqueues a stream and by the worker
    -- that finishes it. The dispatcher reads it without a lock, therefore,
    -- the limit is approximate.
      liveStreams :: Counter

    -- | Number of streams queued by 'enqueue', excluding the 'auxiliary'
    -- streams, whose output has not been queued entirely. The channel is shut
    -- down when it becomes 0. 'Nothing' if the 'allowAuxiliary' option is not
    -- set.
    --
    -- The streams are counted when they are queued, but the configuration of a
    -- stream is known only when it is evaluated. So an auxiliary stream
    -- subtracts itself when it starts, and adds itself back when it ends as it
    -- is subtracted like any other stream after that.
    --
    -- [LOCKING] Updated by the thread that enqueues a stream and by the
    -- workers.
    , mainStreams :: Maybe Counter

    -- | Stop the channel with a 'ChildStopChannel' event, when 'mainStreams'
    -- becomes 0.
    , stopMain :: IO ()
    }

-- | The fields of a channel used by 'yieldWith'. They are in one field of
-- 'Channel', so that a closure that yields captures only this field.
data YieldTarget a = YieldTarget
    {
    -- | Maximum size of the 'ytOutputQueue'. The actual worst case buffer
    -- could be double of this as the event loop may read the queue and the
    -- workers may fill it up even before the event loop has started
    -- consuming.
      ytMaxBuffer :: Limit

    -- | This is capped to 'ytMaxBuffer' if set to more than that. Otherwise
    -- potentially each worker may yield one value to the buffer in the worst
    -- case exceeding the requested buffer size.
    , ytMaxWorkers :: Limit

    -- | Total number of active worker threads.
    --
    -- [LOCKING] Updated locked, by the event loop thread when dispatching a
    -- worker and by a worker thread when the thread stops. This is read
    -- without lock at several places where we want to rely on an approximate
    -- value. Updates to this must be async signal safe because we rely on it
    -- for cleanup and cleanup may hang and leave unfinished threads if this is
    -- not correct.
    , ytWorkerCount :: Counter

    -- XXX For better efficiency we can try a preallocated array type (perhaps
    -- something like a vector) that allows an O(1) append. That way we will
    -- avoid constructing and reversing the list. Possibly we can also avoid
    -- the GC copying overhead. When the size increases we should be able to
    -- allocate the array in chunks.
    --
    -- XXX We can use a per-CPU data structure to reduce the locking overhead.
    -- However, a per-cpu structure cannot guarantee the exact sequence in
    -- which the elements were added, though that may not be important.
    --
    -- XXX We can send a bundle of events of one type coaleseced together in an
    -- unboxed structure.

    -- | (events, count): worker event queue of the channel. This is where the
    -- workers queue the results and other events.
    --
    -- [LOCKING] Frequently locked. This is locked and updated by workers on
    -- each yield, and locked, updated by the event loop thread once in a while
    -- for reading. Workers' locking contention may be high if there are a
    -- large number of workers.
    , ytOutputQueue :: IORef ([ChildEvent a], Int)

    -- | Door bell for workers to wakeup the event loop.
    --
    -- [LOCKING] Infrequently locked. Used only when the 'ytOutputQueue'
    -- transitions from empty to non-empty, or a work item is queued by a
    -- worker to the work queue and 'doorBellOnWorkQ' is set by the event loop.
    --
    -- We also use this for workerCount decrement, we wait on this during
    -- cleanup. So any workerCount decrement must send a doorBell.
    , ytDoorBell :: MVar ()
    }

-- | A mutable channel to evaluate multiple streams concurrently and provide
-- the combined results as output stream.
--
-- There are only two actors working on the channel data structure, the event
-- processing loop (single thread), and the workers (multiple threads). Locking
-- notes are provided below for concurrent access.
data Channel m a = Channel
    {
     -- XXX Do we need this? We store the runner in the work q, is that enough?
     -- This seems to be used only by the 'ordered' stream as of now.

     -- | Runner for the monadic actions in the stream. Captures the monad
     -- state at the point where the channel was created and uses the same
     -- state to run all actions.
      svarMrun :: RunInIO m

    ---------------------------------------------------------------------------
    -- Output queue related
    ---------------------------------------------------------------------------

    -- | The output queue, its door bell, and the limits and the worker count
    -- that a worker checks when it yields. See 'YieldTarget'.
    , yieldTarget :: YieldTarget a

    -- XXX Can we use IO instead of m here?

    -- | Function to read the output queue of the channel, depends on the rate
    -- control option.
    , readOutputQ :: m [ChildEvent a]

    -- | Function to invoke after all the events read in a batch are processed
    -- i.e. before we go on to read the next batch, depends on the rate control
    -- option.
    , postProcess :: m Bool

    ---------------------------------------------------------------------------
    -- Work and rate control
    ---------------------------------------------------------------------------

    -- | The 'liveStreams' and 'mainStreams' counters.
    , streamCounts :: StreamCounts

    -- | Tracks how many yields are remaining before the channel stops, used
    -- when the 'maxYields' or the 'promptStop' option is enabled. It is set
    -- below zero when the channel stops, see 'channelStopping'.
    --
    -- [LOCKING] Read only access by event loop when dispatching a worker.
    -- Decremented by workers when picking work and undo decrement if the
    -- worker does not yield a value.
    , remainingYields :: Maybe (IORef Count)

    -- | Determine if the work queue is empty. It does not check the
    -- reordering heap or the yield limit, see 'isWorkDone'.
    , isWorkQueueEmpty :: IO Bool

    -- | Rate control information for the channel used when 'rate' control is
    -- enabled,
    , yieldRateInfo :: Maybe YieldRateInfo

    ---------------------------------------------------------------------------
    -- Work queue related
    ---------------------------------------------------------------------------

    -- | When set to True, ring 'outputDoorBell' when a work item is queued on
    -- the work queue. This is set by the dispatcher before going to sleep. It
    -- wants to be woken up whenever the work queue got more work to do so that
    -- it can dispatch a worker.
    , doorBellOnWorkQ :: IORef Bool

    -- XXX instead of this we should use a dispatcher setting.

    -- | This is a hook which is invoked whenever the tail of the stream is
    -- re-enqueued on the work queue. Normally, this is set to a noop. When
    -- 'eager' option is enabled this is set to an unconditional worker
    -- dispatch function. This ensures that we eagerly send a worker as long
    -- as there is work to do.
    --
    -- NOTE that this is called from a worker context, therefore we should
    -- consider appropriate locking semantics.
    , eagerDispatch :: m ()

    -- | Enqueue a stream for evaluation on the channel. The first element of
    -- the tuple is the runner function which is used to run the stream actions
    -- in a specific monadic context.
    , enqueue :: (RunInIO m, StreamK m a) -> IO ()

    -- | Determine if the reordering heap of an 'ordered' channel is empty. It
    -- is always 'True' if the channel is not 'ordered'.
    , isReorderHeapEmpty :: IO Bool

    -- | The number of entries in the reordering heap of an 'ordered' channel.
    -- It is 0 if the channel is not 'ordered', or if the entry at the top of
    -- the heap is next in the output sequence. In the latter case a worker can
    -- reduce the heap, therefore, the heap must not limit the dispatch.
    , reorderHeapSize :: IO Int

    -- | Worker function. It is implicitly aware of the work queue. It dequeues
    -- a work item from the queue and runs it. It keeps on doing this in a loop
    -- until it determines that it needs to stop.
    --
    -- Normally, the worker stops when the work queue becomes empty or the work
    -- rate is higher than the target rate when rate control is enabled. It
    -- stops by sending a 'ChildStop' event to the channel
    --
    -- When rate control is enabled, the worker is dispatched with a
    -- 'WorkerInfo' record which is used by the worker to maintain rate control
    -- information and communicate it to the channel.
    , workLoop :: Maybe WorkerInfo -> m ()

    -- | Runs the 'workLoop' in the worker thread, see 'runWorkLoopWith'.
    , runWorkLoop :: Maybe WorkerInfo -> IO (Maybe (m ()))

    -- | The workers whose 'workLoop' ended early because the monad
    -- short-circuited, with the action that restores the final monad state of
    -- the worker. A worker adds itself to the list before it sends the
    -- 'ChildStop' event. The consumer removes the worker from the list and
    -- runs the action when it processes that event, see 'takeEarlyExit'.
    , earlyExits :: IORef [(ThreadId, m ())]

    ---------------------------------------------------------------------------
    -- Worker thread accounting
    ---------------------------------------------------------------------------

    -- | Tracks all active worker threads. An entry is added by the dispatcher
    -- when a worker is dispatched, and removed whenever the event processing
    -- loop receives a 'ChildStop' event.
    --
    -- [LOCKING] Normally, this is updated only by the event loop thread, but
    -- in case of eager dispatch (done in worker context) it is updated by a
    -- worker. So reads from the event loop should be mindful of that.
    -- Updates to this must be async signal safe because we rely on it for
    -- cleanup and cleanup may leave unfinished threads if a thread is forked
    -- but this is not updated.
    , workerThreads :: IORef (Set ThreadId)

    -- | Add a newly forked worker to 'workerThreads'. With 'eager' dispatch a
    -- worker can fork a worker, and the stop event of the new worker can be
    -- processed before the new worker is added. 'modifyThread' handles that,
    -- because it deletes a thread that is already present. Without 'eager'
    -- only the consumer forks workers and processes their stop events, so
    -- 'addThread' is used, which does not ring 'outputDoorBell'.
    , registerThread :: ThreadId -> IO ()

    -- | Remove a stopped worker from 'workerThreads', called when its
    -- 'ChildStop' event is processed. See 'registerThread' for the eager
    -- case.
    , deregisterThread :: ThreadId -> IO ()

    -- | Used when 'ordered' is enabled. This is a lock to stop the workers one
    -- at a time. Stopping one might affect whether the other should stop.
    , workerStopMVar :: MVar ()

    ---------------------------------------------------------------------------
    -- Channel cleanup --
    ---------------------------------------------------------------------------
    -- | A weak IORef to call a cleanup function when the channel is garbage
    -- collected.
    , svarRef :: Maybe (IORef ())

    -- | Set by 'shutdown', 'abort', a worker exception, the end of the last
    -- main stream, and the cleanup. When it is set no more workers are
    -- dispatched. The work loops do not read it. When the channel has a
    -- 'remainingYields' counter, the counter is set below zero at the same
    -- time, and a running worker stops at its next yield and does not take
    -- another stream from the work queue. Otherwise a running worker continues
    -- until the buffer is full or the consumer kills it.
    --
    -- [LOCKING] Written by any thread, read without a lock.
    , channelStopping :: IORef Bool

    -- | 'True' after 'cleanupChan' has finished. 'cleanupChan' takes the
    -- 'MVar' while it runs, so only one caller runs the cleanup and the other
    -- callers wait until it finishes.
    , channelStopped :: MVar Bool

    ---------------------------------------------------------------------------
    -- Channel Stats --
    ---------------------------------------------------------------------------
    -- | Stats collection.
    , svarStats :: SVarStats

    ---------------------------------------------------------------------------
    -- Diagnostics --
    ---------------------------------------------------------------------------
    -- | When 'inspect' mode is enabled we report diagnostic data about the
    -- channel at certain points.
    , svarInspectMode :: Bool
    -- | threadId of the thread that created the channel
    , svarCreator :: ThreadId

    -- XXX Add a map of dispatcher thread to worker thread.
    }

-------------------------------------------------------------------------------
-- Channel Config
-------------------------------------------------------------------------------

-- XXX we can put the resettable fields in a oneShotConfig field and others in
-- a persistentConfig field. That way reset would be fast and scalable
-- irrespective of the number of fields.
--
-- XXX make all these Limited types and use phantom types to distinguish them

-- | How workers are dispatched to evaluate the streams in a channel.
data Dispatch =
      DispatchLazy -- ^ dispatch workers on consumer demand
    | DispatchEager -- ^ dispatch workers without waiting for demand
    | DispatchRate Rate -- ^ dispatch workers to achieve the given rate

-- | When the channel stops, set by the deprecated 'stopWhen' option. This is
-- used internally in place of the deprecated 'StopWhen'.
data StopCondition =
      FirstStreamStops -- ^ Stop when the first stream ends.
    | AllStreamsStop   -- ^ Stop when all the streams end.
    | AnyStreamStops   -- ^ Stop when any one stream ends.

-- | An abstract type for specifying the configuration parameters of a
-- 'Channel'. Use @Config -> Config@ modifier functions to modify the default
-- configuration. See the individual modifier documentation for default values.
--
data Config = Config
    { -- one shot configuration, automatically reset for each API call
      -- streamVar   :: Maybe (SVar t m a)
      _yieldLimit  :: Maybe Count

    -- persistent configuration, state that remains valid until changed by
    -- an explicit setting via a combinator.
    , _threadsHigh    :: Limit
    , _bufferHigh     :: Limit

    -- XXX _streamLatency is used only with DispatchRate, it can be moved
    -- into that constructor.
    , _streamLatency  :: Maybe NanoSecond64 -- bootstrap latency
    , _dispatch  :: Dispatch
    , _inspect    :: Bool
    , _stopCondition :: StopCondition
    , _ordered :: Bool
    , _interleaved :: Bool
    , _bound :: Bool
    , _allowAuxiliary :: Bool

    -- XXX We can also use resource-t to release the channel. But that will
    -- require a MonadResource constraint. It is a bigger change, we can plan
    -- in future. With MonadResource, runResourceT will have to be called to
    -- create a scope. Here we have an option to use prompt release or GC
    -- release, but there are chances of missing a prompt release when the
    -- option is provided to the programmer instead of always enforcing it.
    --
    -- We could store Channel m a, here instead of a deallocation function, if
    -- we make the Config type as "Config m a". That way we can also share
    -- channels across multiple computations.
    , _release :: Maybe (IO () -> IO ())
    }

-------------------------------------------------------------------------------
-- State defaults and reset
-------------------------------------------------------------------------------

defaultMaxThreads, defaultMaxBuffer :: Limit
defaultMaxThreads = Limited magicMaxBuffer
defaultMaxBuffer = Limited magicMaxBuffer

-- | The fields prefixed by an _ are not to be accessed or updated directly but
-- via smart accessor APIs. Use get/set routines instead of directly accessing
-- the Config fields
defaultConfig :: Config
defaultConfig = Config
    { -- streamVar = Nothing
      _yieldLimit = Nothing
    , _threadsHigh = defaultMaxThreads
    , _bufferHigh = defaultMaxBuffer
    , _streamLatency = Nothing
    , _dispatch = DispatchLazy
    , _inspect = False
    , _stopCondition = AllStreamsStop
    , _ordered = False
    , _interleaved = False
    , _bound = False
    , _allowAuxiliary = False
    , _release = Nothing
    }

-------------------------------------------------------------------------------
-- Smart get/set routines for State
-------------------------------------------------------------------------------

-- | The maximum number of yields that this channel would produce. The Channel
-- automatically stops after that. This could be used to limit the speculative
-- execution beyond the limit.
--
-- 'Nothing' means there is no limit.
--
-- Keep in mind that checking this limit all the time has a performance
-- overhead.
--
-- Known Bugs: for ordered streams the actual count can be less or more than
-- expected, the streams waiting in the reordering heap are drained without
-- checking the limit.
maxYields :: Maybe Int64 -> Config -> Config
maxYields lim st =
    st { _yieldLimit =
            case lim of
                Nothing -> Nothing
                Just n  ->
                    if n <= 0
                    then Just 0
                    else Just (fromIntegral n)
       }

getYieldLimit :: Config -> Maybe Count
getYieldLimit = _yieldLimit

-- | When 'True', a running worker stops at its next yield, and does not take
-- another stream from the work queue, when the channel stops. The channel
-- stops on 'shutdown', 'abort', an exception in a worker, or the end of the
-- last main stream. When 'False', a running worker continues until the
-- buffer is full or the consumer kills it, and it may take more streams from
-- the work queue in the meantime. The default value is 'False'.
--
-- 'promptStop' 'True' is the same as 'maxYields' with an infinite limit: the
-- workers check the yield limit at each yield, with the same performance
-- overhead, and the limit is exhausted when the channel stops. If 'maxYields'
-- is set the stop is always prompt, and 'promptStop' has no effect.
-- 'maxYields' 'Nothing' after 'promptStop' 'True' disables the prompt stop.
promptStop :: Bool -> Config -> Config
promptStop flag st =
    case _yieldLimit st of
        Nothing | flag -> st { _yieldLimit = Just maxBound }
        Just n | not flag && n == maxBound -> st { _yieldLimit = Nothing }
        _ -> st

-- | Specify the maximum number of threads that can be spawned by the channel.
-- A value of 0 resets the thread limit to default, a negative value means
-- there is no limit. The default value is 1500.
--
-- The number of threads is also limited by 'maxBuffer', because each active
-- worker reserves one slot in the buffer. A value greater than 'maxBuffer' has
-- the same effect as a value equal to 'maxBuffer'. To use more than 1500
-- threads, which is the default 'maxBuffer', increase 'maxBuffer' as well.
--
-- When the actions in a stream are IO bound, having blocking IO calls, this
-- option can be used to control the maximum number of in-flight IO requests.
-- When the actions are CPU bound this option can be used to control the amount
-- of CPU used by the stream.
--
maxThreads :: Int -> Config -> Config
maxThreads n st =
    st { _threadsHigh =
            if n < 0
            then Unlimited
            else if n == 0
                 then defaultMaxThreads
                 else Limited (fromIntegral n)
       }

getMaxThreads :: Config -> Limit
getMaxThreads = _threadsHigh

-- | Specify the maximum size of the buffer for storing the results from
-- concurrent computations. If the buffer becomes full we stop spawning more
-- concurrent tasks until there is space in the buffer.
-- A value of 0 resets the buffer size to default, a negative value means
-- there is no limit. The default value is 1500.
--
-- Each active worker reserves one slot in the buffer, even if it is blocked,
-- so the number of workers is limited to 'maxBuffer' as well as 'maxThreads'.
--
-- The consumer removes all the available results from the buffer at once and
-- then processes them one at a time, while the workers may fill the buffer
-- again. Therefore, up to twice 'maxBuffer' results may be evaluated ahead of
-- the consumer. The limit is approximate, with 'eager' it may be exceeded by a
-- few elements.
--
-- CAUTION! using an unbounded 'maxBuffer' value (i.e. a negative value)
-- coupled with an unbounded 'maxThreads' value is a recipe for disaster in
-- presence of infinite streams, or very large streams.  Especially, it must
-- not be used when 'pure' is used in 'ZipAsyncM' streams as 'pure' in
-- applicative zip streams generates an infinite stream causing unbounded
-- concurrent generation with no limit on the buffer or threads.
--
maxBuffer :: Int -> Config -> Config
maxBuffer n st =
    st { _bufferHigh =
            if n < 0
            then Unlimited
            else if n == 0
                 then defaultMaxBuffer
                 else Limited (fromIntegral n)
       }

getMaxBuffer :: Config -> Limit
getMaxBuffer = _bufferHigh

-- | Specify the stream evaluation rate of a channel.
--
-- A 'Nothing' value means there is no smart rate control, concurrent execution
-- blocks only if 'maxThreads' or 'maxBuffer' is reached, or there are no more
-- concurrent tasks to execute. This is the default.
--
-- When rate (throughput) is specified, concurrent production may be ramped
-- up or down automatically to achieve the specified stream throughput. The
-- specific behavior for different styles of 'Rate' specifications is
-- documented under 'Rate'.  The effective maximum production rate achieved by
-- a channel is governed by:
--
-- * The 'maxThreads' limit
-- * The 'maxBuffer' limit
-- * The maximum rate that the stream producer can achieve
-- * The maximum rate that the stream consumer can achieve
--
-- Maximum production rate is given by:
--
-- \(rate = \frac{maxThreads}{latency}\)
--
-- If we know the average latency of the tasks we can set 'maxThreads'
-- accordingly.
--
-- 'rate' and 'eager' are mutually exclusive, the one applied last takes
-- effect. A 'Just' value turns off 'eager'.
--
rate :: Maybe Rate -> Config -> Config
rate r st =
    case r of
        Just x -> st { _dispatch = DispatchRate x }
        Nothing ->
            case _dispatch st of
                DispatchRate _ -> st { _dispatch = DispatchLazy }
                _ -> st

getStreamRate :: Config -> Maybe Rate
getStreamRate st =
    case _dispatch st of
        DispatchRate r -> Just r
        _ -> Nothing

_setStreamLatency :: Int -> Config -> Config
_setStreamLatency n st =
    st { _streamLatency =
            if n <= 0
            then Nothing
            else Just (fromIntegral n)
       }

getStreamLatency :: Config -> Maybe NanoSecond64
getStreamLatency = _streamLatency

-- XXX Rename to "inspect"

-- | Print debug information about the 'Channel' when the stream ends. When the
-- stream does not end normally, the channel debug information is printed when
-- the channel is garbage collected. If you are expecting but not seeing the
-- debug info try adding a 'performMajorGC' before the program ends.
--
inspect :: Bool -> Config -> Config
inspect flag st = st { _inspect = flag }

getInspectMode :: Config -> Bool
getInspectMode = _inspect

-- | Decides how prompt is the concurrent execution of input streams:
--
-- * 'False': the number of streams evaluated concurrently is adjusted
-- automatically based on the consumer demand. 'maxThreads' and 'maxBuffer'
-- set the upper limits.
-- * 'True': as many streams as 'maxThreads' and 'maxBuffer' allow are
-- started immediately, without waiting for the consumer demand.
--
-- The default value is 'False'.
--
-- /Eager with depth-first/, @eager True . interleaved False@: at most
-- 'maxThreads' streams from the head of the input are evaluated at a time.
-- When one of them finishes, the next stream in the input is started. A
-- stream keeps yielding elements until the buffer limit is reached and then
-- it is suspended. Therefore, a single stream can use the entire buffer. The
-- stream suspended last is resumed first, and the order in which streams are
-- suspended is not deterministic. Some streams may not start, or resume,
-- for a long time.
--
-- /Eager with breadth-first/, @eager True . interleaved True@: the streams are
-- evaluated in round robin order. A stream yields one element, is suspended,
-- and the next stream is started. At most 'maxThreads' streams are evaluated
-- concurrently. The buffer is shared by all the streams, and no single
-- stream can use all of it.
--
-- /Full Concurrency/: a stream that is blocked in an effect, for example a
-- timer, occupies one thread and one buffer slot until the effect returns. To
-- evaluate all the streams concurrently when some or all of them may block,
-- 'maxThreads' and 'maxBuffer' must both be at least the number of streams.
-- For example, two streams, one of which is a timer, require 'maxBuffer' to be
-- at least 2; if it is 1, the other stream is not evaluated while the timer is
-- waiting. Use 'eager' to guarantee that the timer starts promptly. Use
-- 'interleaved' to ensure that a single stream does not consume the entire
-- buffer, blocking other streams from running.
--
-- 'eager' and 'rate' are mutually exclusive, the one applied last takes
-- effect. @eager True@ removes any 'rate' setting.
--
eager :: Bool -> Config -> Config
eager flag st =
    if flag
    then st { _dispatch = DispatchEager }
    else
        case _dispatch st of
            DispatchEager -> st { _dispatch = DispatchLazy }
            _ -> st

getEagerDispatch :: Config -> Bool
getEagerDispatch st =
    case _dispatch st of
        DispatchEager -> True
        _ -> False

{-# DEPRECATED StopWhen, FirstStops, AllStop, AnyStops
    "Please use onStop instead." #-}
-- | Specify when the 'Channel' should stop. Deprecated along with the
-- 'stopWhen' option, use the per stream option 'onStop' instead.
data StopWhen =
      FirstStops -- ^ Stop when the first stream ends.
    | AllStop    -- ^ Stop when all the streams end.
    | AnyStops   -- ^ Stop when any one stream ends.

{-# DEPRECATED stopWhen "Please use onStop instead." #-}
-- | Specify when the 'Channel' should stop.
--
-- Deprecated. Use 'onStop' for each stream instead. 'AnyStops' is equivalent
-- to @onStop Shutdown@ for every stream, and 'FirstStops' is equivalent to
-- @onStop Shutdown@ for the first stream.
--
-- With 'parConcatMapWith' and 'parListWith', 'stopWhen' sets the default
-- 'onStop' value; a stream that specifies 'onStop' uses its own value.
--
-- >>> import qualified Streamly.Data.Stream.Prelude as Stream
-- >>> stop = Stream.onStop Stream.Shutdown
--
-- 'FirstStops' with @parList@:
--
-- >>> parListFst cfg = Stream.parListWith cfg . zip (stop : repeat id)
--
-- 'FirstStops' with @parConcatMap@, using the index of the element:
--
-- >>> stopFirst (i, _) = if i == 0 then stop else id
-- >>> :{
-- parConcatMapFst cfg f =
--     Stream.parConcatMapWith cfg stopFirst (f . snd) . Stream.indexed
-- :}
--
stopWhen :: StopWhen -> Config -> Config
stopWhen cond st = st { _stopCondition = toCondition cond }

    where

    toCondition FirstStops = FirstStreamStops
    toCondition AllStop = AllStreamsStop
    toCondition AnyStops = AnyStreamStops

getStopCondition :: Config -> StopCondition
getStopCondition = _stopCondition

-- | When enabled, the results are produced in the same sequence as a serial
-- evaluation would produce.
--
-- A stream that is not next in the output sequence is evaluated only up to
-- its first element; the rest of that stream is evaluated after all the
-- earlier streams have finished. When each stream has a single element, as
-- in @parMapM@, all the elements are evaluated concurrently. When the
-- streams have many elements, only their first elements are evaluated
-- concurrently. For example, @parList@ on four streams of 20 elements each,
-- with a 5 ms effect per element, takes 400 ms with 'ordered' and 100 ms
-- without it.
--
-- /Note:/ Not supported with 'interleaved'.
--
ordered :: Bool -> Config -> Config
ordered flag st = st { _ordered = flag }

getOrdered :: Config -> Bool
getOrdered = _ordered

-- | Specify the order in which the workers evaluate the streams. The default
-- value is 'False'.
--
-- * 'False': depth first. A worker evaluates a stream until it ends or the
-- output buffer is full. When the workers are dispatched again, the streams
-- already started are resumed before starting new streams.
-- * 'True': breadth first. A worker evaluates one element of a stream, queues
-- the rest of the stream after all the other streams and evaluates the next
-- stream in the queue. All the streams are scheduled in a round robin fashion
-- over a limited number of threads. If there is no other stream in the queue
-- the worker continues with the same stream.
--
-- If there are enough workers for all the streams, and the output buffer is
-- not full, the order is the same in both the cases, each worker evaluates one
-- stream.
--
-- This option does not determine when the workers are dispatched, see 'eager'
-- for that. Both the options can be used together.
--
-- /Note:/ Can only be used on finite number of streams.
--
-- /Note:/ Not supported with 'ordered'.
--
interleaved :: Bool -> Config -> Config
interleaved flag st = st { _interleaved = flag }

getInterleaved :: Config -> Bool
getInterleaved = _interleaved

-- | Spawn bound threads (i.e., spawn threads using 'forkOS' instead of
-- 'forkIO'). The default value is 'False'.
--
-- Bound threads require the threaded runtime, they are not supported with
-- the JavaScript backend.
--
-- /Unimplemented/
boundThreads :: Bool -> Config -> Config
boundThreads flag st = st { _bound = flag }

_getBound :: Config -> Bool
_getBound = _bound

-- | Allow 'auxiliary' streams on the channel. The default value is 'True'
-- in 'parConcatMapWith' and 'parListWith', and 'False' in the other
-- combinators.
--
-- When it is set, the channel counts the streams that are not 'auxiliary'
-- streams, and stops when this count becomes 0. The count costs two atomic
-- updates for each stream. Set it to 'False' to avoid the cost when no
-- stream is 'auxiliary', e.g. when the streams use only 'onStop'. An
-- 'auxiliary' stream on a channel without this option raises an exception.
--
allowAuxiliary :: Bool -> Config -> Config
allowAuxiliary flag st = st { _allowAuxiliary = flag }

getAllowAuxiliary :: Config -> Bool
getAllowAuxiliary = _allowAuxiliary

-- | A concurrent stream allocates worker threads to evaluates actions in the
-- stream concurrently. When an exception (sync or async) occurs in the code
-- outside the scope of the stream generation code, these workers need to be
-- stopped promptly. To enable that we can use an 'AcquireIO' bracket from the
-- surrounding scope. When 'AcquireIO' scope ends the channel is automatically
-- cleaned up.
--
-- Here is an example:
--
-- >>> import Control.Monad (when)
-- >>> import Control.Concurrent (threadDelay)
-- >>> import Data.Function ((&))
-- >>> import System.IO (hClose, IOMode(..), openFile)
--
-- >>> import qualified Streamly.Data.Fold as Fold
-- >>> import qualified Streamly.Data.Stream.Prelude as Stream
-- >>> import qualified Streamly.Control.Exception as Exception
--
-- >>> :{
-- close x h = do
--  putStrLn $ "closing: " ++ x
--  hClose h
-- :}
--
-- >>> :{
-- action ref =
--      Stream.fromList ["file1", "file2"]
--    & Stream.parMapM (Stream.useAcquire ref)
--        (\x -> do
--            (h, release) <- Exception.acquire ref (openFile x ReadMode) (close x)
--            -- use h here
--            threadDelay 1000000
--            when (x == "file1") $ do
--                putStrLn $ "Manually releasing: " ++ x
--                release
--            return x
--        )
--    & Stream.trace print
--    & Stream.fold Fold.drain
-- :}
--
-- >>> run = Exception.withAcquireIO action
--
useAcquire :: AcquireIO -> Config -> Config
useAcquire f cfg = cfg { _release = Just (registerWith Priority1 f) }

-- | Clear the resource release registration function.
clearAcquire :: Config -> Config
clearAcquire cfg = cfg { _release = Nothing }

getCleanup :: Config -> Maybe (IO () -> IO ())
getCleanup = _release

-- | Set the cleanup registration function returned by 'getCleanup'. Used to
-- copy the 'useAcquire' setting from one config to another.
setCleanup :: Maybe (IO () -> IO ()) -> Config -> Config
setCleanup f cfg = cfg { _release = f }

-------------------------------------------------------------------------------
-- Stream Config
-------------------------------------------------------------------------------

-- | Specifies what the 'Channel' does when one of its streams ends. It does not
-- apply to a stream that ends with an exception, the exception is raised in the
-- output stream in all cases.
data OnStop =
      Ignore   -- ^ Keep evaluating the other streams. This is the default.
    | Shutdown -- ^ Stop all streams, yield the output in the buffer and end
               -- the output stream after all the workers have stopped.
    | Abort    -- ^ Like 'Shutdown' but the output stream does not wait for
               -- the workers to stop.
    deriving (Eq, Show)

-- XXX Possible StreamConfig options. An option belongs here only if it needs
-- the channel: 'onStop' calls shutdown or abort on the channel, 'auxiliary'
-- changes the count of main streams. If wrapping the stream before
-- adding it has the same effect, the option is not needed:
--
-- * Exception handling: @Stream.handle (\_ -> Stream.nil)@ ends the stream
--   normally, with @onStop Shutdown@ the channel stops without the exception.
-- * A limit on the yields or the time of a stream: @take@, @takeInterval@.
-- * An action when the stream ends: @Stream.append s (Stream.nilM action)@.
--
-- Options that need the channel:
--
-- * priority: with a priority queue as the work queue, the priority of the
--   stream in the queue. It gives a best first traversal.
-- * A dedicated worker: a thread is started for the stream when it is added,
--   and it is not counted in maxThreads. For timer, heartbeat or monitor
--   streams. 'parTakeInterval' uses eager, interleaved and an extra buffer
--   slot so that its timer stream starts and keeps its worker. Workers take
--   their work from the shared work queue, so this needs a separate dispatch
--   path.
-- * bound: run only this stream in a bound thread, e.g. for a stream calling
--   C code that uses thread local state. It needs a separate dispatch path,
--   like a dedicated worker.
-- * A buffer quota: the maximum number of elements of this stream in the
--   output buffer, so that a fast stream does not block the others. This
--   needs a counter for each stream, updated on each yield.
-- * A label: a name for the stream used in the 'inspect' statistics and in
--   the debug output.

-- | An abstract type for specifying the configuration of one of the streams
-- evaluated by a 'Channel'. Use @StreamConfig -> StreamConfig@ modifier
-- functions to modify the default configuration.
data StreamConfig = StreamConfig
    { _onStop :: OnStop
    , _auxiliary :: Bool
    }

-- | The default configuration: 'onStop' is 'Ignore' and 'auxiliary' is
-- 'False'.
defaultStreamConfig :: StreamConfig
defaultStreamConfig = StreamConfig
    { _onStop = Ignore
    , _auxiliary = False
    }

-- | Specify what the 'Channel' does when the stream ends. The default is
-- 'Ignore'.
--
-- With 'Ignore' the channel keeps evaluating the other streams. With
-- 'Shutdown' and 'Abort' no more workers are dispatched. A running worker
-- continues until the buffer is full or it is killed, or with 'promptStop'
-- until its next yield, its output after the stop is discarded. The output in
-- the buffer, including any exceptions, is yielded before the output stream
-- ends. With 'Shutdown' the output stream ends after all the workers have
-- stopped, see 'shutdown'. With 'Abort' the output stream ends without waiting
-- for the workers, see 'abort'.
onStop :: OnStop -> StreamConfig -> StreamConfig
onStop val cfg = cfg { _onStop = val }

getOnStop :: StreamConfig -> OnStop
getOnStop = _onStop

-- | When 'True', the stream is marked as an auxiliary stream. When all the
-- non-auxiliary streams end, the channel stops. The default value is 'False'.
-- The channel must allow auxiliary streams, see 'allowAuxiliary'.
--
-- Use cases: an auxiliary timer, using @onStop Abort@, limits the time of
-- multiple main streams; an auxiliary endless heartbeat stream, or a progress
-- check stream or event source stream merging with the main streams.
--
-- An auxiliary stream is scheduled like any other stream. Without
-- 'interleaved', the streams are not evaluated fairly in round-robin fashion.
-- An endless auxiliary stream may keep the main streams from running, and then
-- the channel does not end. A main stream may also keep an auxiliary stream
-- from running. Use 'interleaved' for fair scheduling.
--
-- /Note:/ Not supported with 'ordered', the channel may not end.
--
auxiliary :: Bool -> StreamConfig -> StreamConfig
auxiliary flag cfg = cfg { _auxiliary = flag }

getAuxiliary :: StreamConfig -> Bool
getAuxiliary = _auxiliary

-------------------------------------------------------------------------------
-- Initialization
-------------------------------------------------------------------------------

newRateInfo :: Config -> IO (Maybe YieldRateInfo)
newRateInfo st = do
    -- convert rate in Hertz to latency in Nanoseconds
    let rateToLatency r = if r <= 0 then maxBound else round $ 1.0e9 / r
    case getStreamRate st of
        Just (Rate low goal high buf) ->
            let l    = rateToLatency goal
                minl = rateToLatency high
                maxl = rateToLatency low
            in mkYieldRateInfo l (LatencyRange minl maxl) buf
        Nothing -> return Nothing

    where

    mkYieldRateInfo latency latRange buf = do
        measured <- newIORef 0
        wcur     <- newIORef (0,0,0)
        wcol     <- newIORef (0,0,0)
        now      <- getTime Monotonic
        wlong    <- newIORef (0,now)
        period   <- newIORef 1
        gainLoss <- newIORef (Count 0)

        return $ Just YieldRateInfo
            { svarLatencyTarget      = latency
            , svarLatencyRange       = latRange
            , svarRateBuffer         = buf
            , svarGainedLostYields   = gainLoss
            , workerBootstrapLatency = getStreamLatency st
            , workerPollingInterval  = period
            , workerMeasuredLatency  = measured
            , workerPendingLatency   = wcur
            , workerCollectedLatency = wcol
            , svarAllTimeLatency     = wlong
            }

-------------------------------------------------------------------------------
-- Rate
-------------------------------------------------------------------------------

-- | Same as @rate (Just $ Rate (r/2) r (2*r) maxBound)@
--
-- Specifies the average production rate of a stream in number of yields
-- per second (i.e.  @Hertz@).  Concurrent production is ramped up or down
-- automatically to achieve the specified average yield rate. The rate can
-- go down to half of the specified rate on the lower side and double of
-- the specified rate on the higher side.
--
avgRate :: Double -> Config -> Config
avgRate r = rate (Just $ Rate (r/2) r (2*r) maxBound)

-- | Same as @rate (Just $ Rate r r (2*r) maxBound)@
--
-- Specifies the minimum rate at which the stream should yield values. As
-- far as possible the yield rate would never be allowed to go below the
-- specified rate, even though it may possibly go above it at times, the
-- upper limit is double of the specified rate.
--
minRate :: Double -> Config -> Config
minRate r = rate (Just $ Rate r r (2*r) maxBound)

-- | Same as @rate (Just $ Rate (r/2) r r maxBound)@
--
-- Specifies the maximum rate at which the stream should yield values. As
-- far as possible the yield rate would never be allowed to go above the
-- specified rate, even though it may possibly go below it at times, the
-- lower limit is half of the specified rate. This can be useful in
-- applications where certain resource usage must not be allowed to go
-- beyond certain limits.
--
maxRate :: Double -> Config -> Config
maxRate r = rate (Just $ Rate (r/2) r r maxBound)

-- | Same as @rate (Just $ Rate r r r 0)@
--
-- Specifies a constant yield rate. If for some reason the actual rate
-- goes above or below the specified rate we do not try to recover it by
-- increasing or decreasing the rate in future.  This can be useful in
-- applications like graphics frame refresh where we need to maintain a
-- constant refresh rate.
--
constRate :: Double -> Config -> Config
constRate r = rate (Just $ Rate r r r 0)

-------------------------------------------------------------------------------
-- Operations
-------------------------------------------------------------------------------

{-# INLINE maxBufferLimit #-}
maxBufferLimit :: Channel m a -> Limit
maxBufferLimit = ytMaxBuffer . yieldTarget

{-# INLINE outputQueue #-}
outputQueue :: Channel m a -> IORef ([ChildEvent a], Int)
outputQueue = ytOutputQueue . yieldTarget

{-# INLINE outputDoorBell #-}
outputDoorBell :: Channel m a -> MVar ()
outputDoorBell = ytDoorBell . yieldTarget

{-# INLINE maxWorkerLimit #-}
maxWorkerLimit :: Channel m a -> Limit
maxWorkerLimit = ytMaxWorkers . yieldTarget

{-# INLINE workerCount #-}
workerCount :: Channel m a -> Counter
workerCount = ytWorkerCount . yieldTarget

-- | Used by workers to send a value to the channel's output stream.
--
-- When a worker is dispatched, a 'WorkerInfo' record is supplied to it by the
-- dispatcher. This record contains the timestamp at the time of dispatch.
-- Whenever the worker yields a value, the yield count in the 'WorkerInfo' is
-- incremented. If the channel has rate control enabled, the yield count and
-- time duration is periodically (based on 'workerPollingInterval') pushed to
-- the channel's 'workerPendingLatency' stat. It is done only if the
-- 'workerPollingInterval' is non-zero.
--
-- Queues the event but returns 'False' if:
--
-- * the buffer limit is exceeding
-- * channel yield rate is exceeding (when rate control is enabled and
-- 'WorkerInfo' is available)
--
-- This is a thread-safe API and can be called by anyone from anywhere. Even a
-- thread that is not registered as a worker with the channel can use it but
-- when rate control is enabled, it might confuse the rate control mechanism if
-- we use workers beyond the knowledge of dispatcher.
--
{-# INLINE yieldWith #-}
yieldWith ::
       Maybe WorkerInfo -- ^ Rate control info for the worker
    -> Channel m a
    -> a
    -> IO Bool -- ^ True means the worker can continue otherwise stop.
yieldWith winfo chan =
    sendYield
        (maxBufferLimit chan)
        (maxWorkerLimit chan)
        (workerCount chan)
        (yieldRateInfo chan)
        (outputQueue chan)
        (outputDoorBell chan)
        winfo

-- | Determine if the 'remainingYields' limit is reached. It is 'False' if the
-- channel has no yield limit. The limit is also reached when the channel
-- stops, see 'channelStopping'.
--
-- The result is reliable only when no worker is running. A running worker
-- decrements the count before it yields, and increments it again if it does
-- not yield.
{-# INLINE yieldLimitReached #-}
yieldLimitReached :: Channel m a -> IO Bool
yieldLimitReached chan =
    case remainingYields chan of
        Just ref -> do
            n <- readIORef ref
            return (n <= 0)
        Nothing -> return False

-- | Determine if the channel has no more work to do: the reordering heap is
-- empty, and the work queue is empty or the yield limit is reached. The
-- workers drain the reordering heap without checking the yield limit,
-- therefore, a non-empty heap is work even if the limit is reached.
--
-- The result is reliable only when no worker is running. A running worker
-- may add work to the work queue or the reordering heap.
{-# INLINE isWorkDone #-}
isWorkDone :: Channel m a -> IO Bool
isWorkDone chan = do
    heapEmpty <- isReorderHeapEmpty chan
    if heapEmpty
    then do
        queueEmpty <- isWorkQueueEmpty chan
        if queueEmpty
        then return True
        else yieldLimitReached chan
    else return False

-- | Count a new stream in 'liveStreams'. Call it before queueing the stream,
-- so that the count is never less than the number of streams in the queue.
{-# INLINE incrLiveStreams #-}
incrLiveStreams :: Channel m a -> IO ()
incrLiveStreams chan = do
    let counts = streamCounts chan
    incrCounter_ 1 (liveStreams counts)
    mapM_ (incrCounter_ 1) (mainStreams counts)

-- | Called by a worker when a stream finishes, to remove it from
-- 'liveStreams'.
{-# INLINE decrLiveStreams #-}
decrLiveStreams :: Channel m a -> IO ()
decrLiveStreams chan = incrCounter_ (-1) (liveStreams (streamCounts chan))

-- | Set 'channelStopping' so that no more workers are dispatched. Set
-- 'remainingYields' far below zero, so that the workers stop at their next
-- yield, and the increments by the running workers do not make it positive.
setStopping :: Channel m a -> IO ()
setStopping chan = do
    atomicWriteIORef (channelStopping chan) True
    mapM_ (`atomicWriteIORef` (minBound `div` 2)) (remainingYields chan)

-- | Call 'setStopping' and queue an event that stops the channel. The flag is
-- set before the event is queued, so that no worker is dispatched after the
-- event.
stopWithEvent :: Channel m a -> ChildEvent a -> IO ()
stopWithEvent chan ev = do
    setStopping chan
    void $ sendEvent (outputQueue chan) (outputDoorBell chan) ev

-- | Decrement the 'mainStreams' counter. Stop the channel when it becomes 0.
{-# NOINLINE decrMainCounter #-}
decrMainCounter :: StreamCounts -> Counter -> IO ()
decrMainCounter counts counter = do
    n <- incrCounter (-1) counter
    when (n == 0) $ stopMain counts

-- | Called by a worker when all the output of a stream has been queued to the
-- output queue. Shuts down the channel if no main streams are left.
{-# INLINE decrMainStreams #-}
decrMainStreams :: Channel m a -> IO ()
decrMainStreams chan =
    let counts = streamCounts chan
     in mapM_ (decrMainCounter counts) (mainStreams counts)

-- | Called by a worker when a stream ends. The action queues the last element
-- of the stream to the output queue. 'liveStreams' is decremented before the
-- action, so that the dispatcher does not count the stream when the element
-- wakes up the consumer. 'mainStreams' is decremented after the action,
-- because the event that stops the channel must be queued after the element.
{-# INLINE streamStoppedWith #-}
streamStoppedWith :: Channel m a -> IO b -> IO b
streamStoppedWith chan action = do
    decrLiveStreams chan
    r <- action
    decrMainStreams chan
    return r

-- | Called by a worker when a stream ends without an element to be queued.
{-# INLINE streamStopped #-}
streamStopped :: Channel m a -> IO ()
streamStopped chan = streamStoppedWith chan (return ())

-- | Called at the start of an auxiliary stream. 'enqueue' counted the stream
-- in 'mainStreams' before its configuration was known, so remove it. If
-- all the main streams have already ended, the count becomes 0 and the
-- channel stops.
--
-- Raise an exception if the channel was not created with 'allowAuxiliary'.
{-# INLINE startAuxiliary #-}
startAuxiliary :: MonadIO m => Channel m a -> m ()
startAuxiliary chan =
    case mainStreams counts of
        Just counter -> liftIO $ decrMainCounter counts counter
        Nothing ->
            error "auxiliary: the channel was not created with allowAuxiliary"

    where

    counts = streamCounts chan

-- | Called at the end of an auxiliary stream, before its stop is processed.
-- Add the stream back to 'mainStreams', because the worker calls
-- 'decrMainStreams' for every stream that stops.
{-# INLINE endAuxiliary #-}
endAuxiliary :: MonadIO m => Channel m a -> m ()
endAuxiliary chan =
    liftIO $ mapM_ (incrCounter_ 1) (mainStreams (streamCounts chan))

-- | Send a 'ChildStop' event to the channel, used when the worker stops
-- yielding and exits. The final update of the collected latency stats in
-- 'WorkerInfo' is pushed to the channel. Upon receiving the 'ChildStop' event
-- the channel would remove the worker from its set of registered workers.
--
-- A worker that uses this API must have been registered on the Channel prior
-- to invoking this API. This is usually done by the dispatcher  when the
-- worker is dispatched.
{-# INLINE stopWith #-}
stopWith :: Maybe WorkerInfo -> Channel m a -> IO ()
stopWith winfo chan =
    sendStop
        (workerCount chan)
        (yieldRateInfo chan)
        (outputQueue chan)
        (outputDoorBell chan)
        winfo

-- | Like 'stopWith' but marks the stop event with the specified exception.
{-# INLINE exceptionWith #-}
exceptionWith :: Maybe WorkerInfo -> Channel m a -> SomeException -> IO ()
exceptionWith _winfo chan e = do
    -- The consumer stops the channel when it receives the exception.
    setStopping chan
    sendException
        (workerCount chan)
        (outputQueue chan)
        (outputDoorBell chan)
        e

-- | Send a 'ChildStopChannel' event to shutdown the channel.
--
-- * No more workers are dispatched.
-- * A running worker continues until the buffer is full or the consumer kills
-- it, and it may take more streams from the work queue. With 'promptStop' it
-- stops at its next yield. The output it queues after the event is
-- discarded.
--
-- The output queued before the event is yielded, including any exceptions.
-- When the consumer receives the event it kills the workers, and the stream
-- ends after all the workers have stopped. See 'abort' to end the stream
-- without waiting for the workers.
--
-- This is a thread-safe API, it can be called from any thread.
--
{-# INLINABLE shutdown #-}
shutdown :: MonadIO m => Channel m a -> m ()
shutdown chan = liftIO $ stopWithEvent chan ChildStopChannel

-- | Like 'shutdown' but the stream ends without waiting for the workers to
-- stop.
--
-- The output queued before the event is yielded, including any exceptions.
-- When the consumer receives the event the stream ends, and the workers are
-- killed by another thread. A worker that cannot be interrupted, and the
-- finalizers run by a worker, may keep running after the stream has ended. If
-- the channel is cleaned up using 'useAcquire', the release waits for the
-- workers to stop.
--
-- This is a thread-safe API, it can be called from any thread.
--
{-# INLINABLE abort #-}
abort :: MonadIO m => Channel m a -> m ()
abort chan = liftIO $ stopWithEvent chan ChildAbortChannel

-- | Dump the channel stats for diagnostics. Used when 'inspect' option is
-- enabled.
{-# NOINLINE dumpChannel #-}
dumpChannel :: Channel m a -> IO String
dumpChannel sv = do
    xs <- sequence $ intersperse (return "\n")
        [ return (dumpCreator (svarCreator sv))
        , return "---------CURRENT STATE-----------"
        , dumpOutputQ (outputQueue sv)
        -- XXX print the types of events in the outputQueue, first 5
        , dumpDoorBell (outputDoorBell sv)
        , dumpNeedDoorBell (doorBellOnWorkQ sv)
        , dumpRunningThreads (workerThreads sv)
        -- XXX print the status of first 5 threads
        , dumpWorkerCount (workerCount sv)
        , return "---------STATS-----------\n"
        , dumpSVarStats (svarInspectMode sv) (yieldRateInfo sv) (svarStats sv)
        ]
    return $ concat xs

-------------------------------------------------------------------------------
-- Cleanup
-------------------------------------------------------------------------------

channelDone :: Channel m a -> String -> IO ()
channelDone chan reason = do
    when (svarInspectMode chan) $ do
        t <- getTime Monotonic
        writeIORef (svarStopTime (svarStats chan)) (Just t)
        printSVar (dumpChannel chan) reason
        -- If there are any other channels referenced by this channel a GC will
        -- prompt them to be cleaned up quickly.
        performMajorGC

-- | @runWorkLoopWith mrun loop@ runs the work loop of a channel in the worker
-- thread, using the monad state captured in @mrun@.
--
-- In a monad that can short-circuit, e.g. 'ExceptT', an action of the stream
-- may end the loop early. In that case the result is 'Just' an action which
-- restores the final monad state of the worker, to be run in the thread of the
-- consumer so that the consumer short-circuits in the same way. If the loop
-- ran to completion the result is 'Nothing', and the monad state of the worker
-- is discarded.
--
-- We cannot inspect the monad state to know whether the monad
-- short-circuited, therefore, we record the completion of the loop.
{-# INLINE runWorkLoopWith #-}
runWorkLoopWith :: MonadRunInIO m => RunInIO m -> m () -> IO (Maybe (m ()))
runWorkLoopWith (RunInIO mrun) loop = do
    completed <- newIORef False
    st <- mrun (loop >> liftIO (writeIORef completed True))
    done <- readIORef completed
    return $ if done then Nothing else Just (restoreM st)

-- | Called by the consumer when it processes the 'ChildStop' event of a
-- worker. If the 'workLoop' of that worker ended early, removes the worker
-- from 'earlyExits' and returns the action that restores its monad state.
{-# INLINE takeEarlyExit #-}
takeEarlyExit :: Channel m a -> ThreadId -> IO (Maybe (m ()))
takeEarlyExit chan tid = do
    -- The list is empty unless the monad short-circuited, check that without
    -- an atomic operation.
    exits <- readIORef (earlyExits chan)
    case exits of
        [] -> return Nothing
        _ -> removeEarlyExit (earlyExits chan) tid

-- Not inlined, it is used only when the monad short-circuited, and it would
-- bring the Eq dictionary of ThreadId into the loop of the consumer.
{-# NOINLINE removeEarlyExit #-}
removeEarlyExit :: IORef [(ThreadId, m ())] -> ThreadId -> IO (Maybe (m ()))
removeEarlyExit ref tid =
    atomicModifyIORef' ref $ \xs ->
        (filter ((/= tid) . fst) xs, lookup tid xs)

-- XXX Handle ThreadAbort while this is running?

-- | Never called from a worker thread. This can be called multiple times and
-- only one will succeed others will block until it finishes. If it is
-- interrupted by an exception the next call does the cleanup.
--
cleanupChan :: Channel m a -> String -> IO ()
cleanupChan chan reason =
    modifyMVar_ (channelStopped chan) $ \stopped -> do
        unless stopped $ do
            -- putStrLn "cleanupChan: START"
            setStopping chan
            go
            channelDone chan reason
            -- putStrLn "cleanupChan: DONE"
        return True

    where

    go = do
        -- Empty the queue so that any new results put the doorbell MVar
        _ <- readOutputQBasic (outputQueue chan)
        cnt <- readCounter (workerCount chan)
        -- Note that the workerSet may not have the threadIds of those workers
        -- which are in the process of dispatch but not yet dispatched. To
        -- ensure that we have aborted all the workers we need to wait until
        -- the worker count drops down to zero, until then we need to watch the
        -- workerset and send ThreadAbort if we find any ThreadId in it. As of
        -- now, this can only happen in the eagerDispatch case as we can
        -- dispatch workers from workers in that case.
        workers <-
            atomicModifyIORefCAS (workerThreads chan) (\x -> (Set.empty,x))
        -- self <- myThreadId
        Prelude.mapM_ (`throwTo` ThreadAbort)
              -- (Prelude.filter (/= self) $ Set.toList workers)
              (Set.toList workers)
        {-
        let setSize = Set.size workers
        putStrLn $ "cleanupChan: thread count: " ++ show cnt
                ++ " workerSet size: " ++ show setSize
        -}
        when (cnt /= 0) $ do
            {-
                withDiagMVar
                    (svarInspectMode chan)
                    (dumpChannel chan)
                    "cleanupChan"
                $ -}
            takeMVar (outputDoorBell chan)
            -- threadDelay 10000
            go

-- | Like 'cleanupChan' but does not wait, the cleanup is done in another
-- thread. Dispatch of workers is stopped before it returns.
cleanupChanAsync :: Channel m a -> String -> IO ()
cleanupChanAsync chan reason = do
    setStopping chan
    void $ forkIO $ cleanupChan chan reason
