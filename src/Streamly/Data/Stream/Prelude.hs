-- |
-- Module      : Streamly.Data.Stream.Prelude
-- Copyright   : (c) 2022 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
-- For upgrading to streamly-0.9.0+ please read the
-- <https://github.com/composewell/streamly/blob/streamly-0.10.0/docs/User/Project/Upgrading-0.8-to-0.9.md Streamly-0.9.0 upgrade guide>.
-- Also, see the "Streamly.Data.Stream.MkType" module for direct replacement of
-- stream types that have been removed in 0.9.0.
--
-- All Stream related combinators including the streamly-core
-- "Streamly.Data.Stream" module, concurrency, time and lifted
-- exception operations. For more pre-release operations also see
-- "Streamly.Internal.Data.Stream.Prelude" module.
--
module Streamly.Data.Stream.Prelude
    (
    -- * "Streamly.Data.Stream"
    -- | All "Streamly.Data.Stream" combinators are re-exported via this
    -- module. For more pre-release combinators also see
    -- "Streamly.Internal.Data.Stream" module.
      module Streamly.Data.Stream

    -- * Concurrent Operations
    -- $concurrency

    -- ** Types
    , MonadAsync

    -- ** Configuration
    , Config

    -- *** Limits
    , maxThreads
    , maxBuffer

    -- *** Rate Control
    , Rate(..)
    , rate
    , avgRate
    , minRate
    , maxRate
    , constRate

    -- *** Scheduling behavior
    , eager
    , ordered
    , interleaved

    -- *** Stop behavior
    , promptStop

    -- *** Resource management
    , useAcquire
    , clearAcquire

    -- *** Diagnostics
    , inspect

    -- *** Auxiliary streams
    , allowAuxiliary

    -- ** Stream Configuration
    -- | The configuration of one of the streams evaluated by a channel, see
    -- 'parConcatMapWith'.
    , StreamConfig
    , OnStop (..)
    , onStop
    , auxiliary

    -- ** Combinators
    -- | Stream combinators using a concurrent channel.

    -- *** Evaluate
    -- | Evaluate a stream as a whole concurrently with respect to the consumer
    -- of the stream.

    , parBuffered

    -- *** Generate
    -- | Generate a stream by evaluating multiple actions concurrently.
    , parRepeatM
    , parReplicateM
    , fromCallback

    -- *** Map
    -- | Map actions on a stream such that the mapped actions are evaluated
    -- concurrently with each other.

    , parMapM
    , parSequence

    -- *** Combine two
    -- | Combine two streams such that each stream as a whole is evaluated
    -- concurrently with respect to the other stream as well as the consumer of
    -- the resulting stream.
    , parZipWithM
    , parZipWith
    , parMergeByM
    , parMergeBy

    -- *** List of streams
    -- | Shares a single channel across many streams.

    , parList
    , parListWith
    -- , zipWithM
    -- , zipWith

    -- *** Stream of streams
    -- **** Apply

    , parCrossApply

    -- **** Concat
    -- | Shares a single channel across many streams.

    , parConcat
    , parConcatMap
    , parConcatMapWith

    -- **** ConcatIterate
    , parConcatIterate

    -- *** Observation
    , parTapCount

    -- * Time Related

    -- ** Timers
    , interject

    -- ** Trimming
    , parTakeInterval
    , takeInterval
    , dropInterval

    -- ** Chunking
    , intervalsOf

    -- ** Sampling
    , sampleIntervalEnd
    , sampleIntervalStart
    , sampleBurstEnd
    , sampleBurstStart

    -- * Lifted Exceptions
    , after
    , bracket
    -- , bracket3
    , finally

    -- ** Deprecated
    , tapCount
    , parEval
    , parApply
    , StopWhen (..)
    , stopWhen
    )
where

import Streamly.Data.Stream
import Streamly.Internal.Data.Stream.Prelude

-- TODO: When maxYields is exported, add the max yield limit to the cases in
-- which a channel stops, in the "Stopping the channel" section below.

-- $concurrency
--
-- == Channels
--
-- At a lower level, concurrency is implemented using channels that support
-- concurrent evaluation of streams. We create a channel, and add one or more
-- streams to it. The channel evaluates multiple streams concurrently and then
-- generates a single output stream from the results. How the streams are
-- combined depends on the configuration of the channel.
--
-- == Primitives
--
-- There are only a few fundamental abstractions for concurrency, 'parBuffered',
-- 'parConcatMap', and 'parConcatIterate', all concurrency combinators can be
-- expressed in terms of these.
--
-- 'parBuffered' evaluates a stream as a whole asynchronously with respect to
-- the consumer of the stream. A worker thread evaluates multiple elements of
-- the stream ahead of time and buffers the results; the consumer of the stream
-- runs in another thread consuming the elements from the buffer, thus
-- decoupling the production and consumption of the stream. 'parBuffered' can be
-- used to run different stages of a pipeline concurrently.
--
-- 'parConcatMap' is used to evaluate multiple actions in a stream concurrently
-- with respect to each other or to evaluate multiple streams concurrently and
-- combine the results. A stream generator function is mapped to the input
-- stream and all the generated streams are then evaluated concurrently, and
-- the results are combined.
--
-- 'parConcatIterate' is like 'parConcatMap' but iterates a stream generator
-- function recursively over the stream. This can be used to traverse trees or
-- graphs.
--
-- == Configuration
--
-- Concurrent combinators take a 'Config' argument which controls the
-- concurrent behavior. For example, maximum number of threads to be used
-- ('maxThreads') or the maxmimum size of the buffer ('maxBuffer'), or how the
-- streams are scheduled with respect to each other ('interleaved'), or how the
-- results are consumed ('ordered').
--
-- Configuration is specified as @Config -> Config@ modifier functions that can
-- be composed together using function composition. For example, to specify the
-- maximum threads we can use @parConcatMap (maxThreads 10)@ if we also want to
-- specify the maximum buffer we can compose the two options @parConcatMap
-- (maxThreads 10 . maxBuffer 100)@. To use default configuration use 'id' as
-- the config modifier e.g. @parConcatMap id@.
--
-- See the @Configuration@ section and individual configuration options'
-- documentation for the default behavior and default values of configuration
-- parameters.
--
-- == Scheduling
--
-- The most important configuration option is to control whether the output of
-- the concurrent execution is consumed in the same order as the corresponding
-- actions in the input stream or as soon as they arrive. The default is the
-- latter, however, we can enforce the original order by using the 'ordered'
-- option.
--
-- Another important option controls when the worker threads are dispatched. By
-- default, the number of workers is automatically increased and decreased
-- based on the consumer demand. When the 'eager' option is on, a worker is
-- dispatched as soon as a stream is added, without waiting for the consumer,
-- if the 'maxThreads' and 'maxBuffer' limits allow it.
--
-- The 'interleaved' option controls the order in which the streams are
-- evaluated. The default order is depth first: the streams already started are
-- evaluated before starting new streams. When 'interleaved' is on, the order
-- is breadth first: all the streams are evaluated in a round robin fashion.
-- Use 'eager' along with 'interleaved' if all the streams must make progress
-- even if the consumer is slow. With 'eager' alone, a few streams may fill the
-- buffer, and the streams already started are evaluated first when there is
-- space in the buffer.
--
-- == Exceptions
--
-- When an action or a stream evaluated by a channel throws an exception, the
-- channel stops. No more workers are dispatched, the output queued before the
-- exception is yielded, the workers are killed, and the exception is thrown
-- in the output stream. The exception ends the output stream, catching it in
-- the output stream does not resume the evaluation of the other actions or
-- streams.
--
-- To continue with the other actions or streams after an exception, convert
-- the exception into an element inside the action or the stream, before it
-- reaches the channel:
--
-- > parConcatMap cfg (Stream.try . g)
-- > parConcatMap cfg (Stream.try . fromEffect . f)
-- > parMapM cfg (try @IOException . f)
--
-- @Stream.try@ is the pre-release @try@ in "Streamly.Internal.Data.Stream".
-- It wraps each element of the stream in @Right@. When the stream throws a
-- synchronous exception, it yields the exception as a @Left@ element, and the
-- rest of the stream is not evaluated. The second line is 'parMapM' with
-- @Stream.try@, the output has a @Left@ element for each action that failed.
--
-- Use @Stream.try@ to catch all the synchronous exceptions, with the exception
-- type @SomeException@. Use @try@ from "Control.Exception" only with a
-- specific exception type, such as @IOException@ in the third line. Do not use
-- @try@ from "Control.Exception" with @SomeException@: it also catches the
-- asynchronous exception @ThreadAbort@ that the channel uses to stop a worker,
-- and the worker then yields a @Left@ element instead of stopping.
--
-- == Stopping the channel
--
-- A channel stops when any of the following occurs:
--
-- * the input and all the streams evaluated by the channel have ended,
-- * the evaluation of a stream in a worker throws an exception,
-- * a stream with @onStop Shutdown@ or @onStop Abort@ ends, or all the
--   streams other than the 'auxiliary' streams have ended,
-- * the consumer does not evaluate the output stream to the end, for example
--   when it uses @Stream.take@.
--
-- In the first case, the output stream ends after all the workers have
-- exited on their own.
--
-- In the other cases, no more workers are dispatched, and the channel stops
-- its running workers by throwing the asynchronous exception @ThreadAbort@ to
-- them:
--
-- * When the evaluation of a stream in a worker throws an exception, the
--   output queued before the exception is yielded, and the exception is raised
--   by the output stream after all the workers have stopped.
-- * With @onStop Shutdown@ or 'auxiliary', the output in the buffer is
--   yielded, and the output stream ends after all the workers have stopped.
-- * With @onStop Abort@, the output in the buffer is yielded, and the output
--   stream ends without waiting for the workers to stop.
-- * When the consumer does not evaluate the output stream to the end, the
--   workers are stopped when the channel is garbage collected, or earlier,
--   when the scope specified by 'useAcquire' ends.
--
-- @ThreadAbort@ is thrown when the consumer has taken the output queued
-- before the stop. When the consumer does not evaluate the output stream to
-- the end, it is thrown when the channel is garbage collected or the
-- 'useAcquire' scope ends. Until then, a running worker continues to evaluate
-- its stream until the buffer is full. The output it generates after the stop
-- is discarded, but the effects of its actions, for example writes to a file,
-- are not undone. With the 'promptStop' option, a running worker stops at its
-- next yield after the channel stops, and does not take another stream from
-- the work queue.
--
-- When a worker is stopped, the finalizers of its stream, installed by
-- 'bracket' or 'finally', run in the worker thread before it exits. With
-- @onStop Abort@, or when the consumer does not evaluate the output stream to
-- the end, the finalizers may run after the output stream has ended.
--
-- A worker must not catch @ThreadAbort@ and continue. Inside a stream
-- evaluated by a channel, catch only a specific exception type, or only
-- synchronous exceptions, for example, use @Stream.try@ and not @try@ from
-- "Control.Exception" to catch @SomeException@. A handler that catches
-- @SomeException@ must throw the exception again if it is asynchronous.
--
-- By default, the output stream ends only after all the workers have exited.
-- Therefore, if a worker catches @ThreadAbort@ and continues, the output
-- stream does not end until that worker exits. With @onStop Abort@, or when
-- the consumer does not evaluate the output stream to the end, the output
-- stream does not wait for the workers, and the worker keeps running after
-- the output stream has ended.
--
-- If the 'inspect' option is enabled, the stats of the channel are printed on
-- stdout when the channel stops.
--
-- == Combinators
--
-- Using the few fundamental concurrency primitives we can implement all the
-- usual streaming combinators with concurrent behavior. Combinators like
-- 'unfoldrM', 'iterateM' that are inherently serial can be evaluated
-- concurrently with respect to the consumer pipeline using 'parBuffered'.
-- Combinators like 'zipWithM', 'mergeByM' can also use 'parBuffered' on the input
-- streams to evaluate them concurrently before combining.
--
-- Combinators like 'repeatM', 'replicateM', 'fromListM', 'sequence', 'mapM' in
-- which all actions are independent of each other can be made concurrent using
-- the 'parConcatMap' operation.
--
-- A concurrent 'repeatM' repeats an action using multiple concurrent
-- executions of the action. Similarly, a concurrent 'mapM' performs the mapped
-- action in independent threads.
--
-- Some common concurrent combinators are provided in this module.
