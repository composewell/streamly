{-# LANGUAGE CPP #-}
-- |
-- Module      : Streamly.Internal.Data.Fold.Time
-- Copyright   : (c) 2019 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
module Streamly.Internal.Data.Fold.Time
    (
      takeInterval
    , takeInterval_
    , intervalsOf
    )
where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, yield)
import Control.Exception (mask_)
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO(..))
import Data.IORef (IORef, mkWeakIORef, newIORef, readIORef, writeIORef)
import Fusion.Plugin.Types (Fuse(..))
import System.Mem.Weak (deRefWeak)
import Streamly.Data.Fold (many)
import Streamly.Internal.Data.Fold (Fold(..), Step (..))

import qualified Streamly.Internal.Data.Stream as Stream (sleep)

#include "DocTestDataFold.hs"

-- XXX A parser can be used to return an input that arrives after the timeout.

-- XXX The foldMany doctest is important for consistency with the "many" fold,
-- and intervalsOf. We should put it in tests.

{-# ANN type TakeIntervalState Fuse #-}
data TakeIntervalState s = TakeIntervalState !Int !(IORef Bool) !ThreadId !s

-- The timer thread gets to run only when the thread driving the fold yields
-- the CPU, which a fused loop that does not allocate never does on its own. So
-- we yield explicitly, once in this many steps.
takeIntervalYieldCount :: Int
takeIntervalYieldCount = 1000

-- This is the timer of Streamly.Internal.Data.Stream.Time.takeInterval_.
--
-- A one-shot timer thread sets a flag at the end of the interval, reading the
-- flag is cheaper than reading the clock for each input.
--
-- The timer thread holds only a weak reference to the flag, so that the flag
-- becomes unreachable when the fold is abandoned, and its finalizer kills the
-- thread. Asynchronous exceptions are masked until the finalizer is installed,
-- otherwise the thread could be left without one.
takeIntervalTimer :: Double -> IO (IORef Bool, ThreadId)
takeIntervalTimer n = mask_ $ do
    ref <- newIORef False
    weak <- mkWeakIORef ref (return ())
    tid <- forkIOWithUnmask $ \unmask -> unmask $ do
        Stream.sleep n
        deRefWeak weak >>= mapM_ (`writeIORef` True)
    _ <- mkWeakIORef ref (killThread tid)
    return (ref, tid)

{-# INLINE takeIntervalInitial #-}
takeIntervalInitial :: MonadIO m =>
       Double
    -> m (Step s b)
    -> (s -> m b)
    -> m (Step (TakeIntervalState s) b)
takeIntervalInitial n initial final = do
    res <- initial
    case res of
        Partial s
            | not (n > 0) -> Done <$> final s
            | otherwise -> do
                (ref, tid) <- liftIO $ takeIntervalTimer n
                -- Let the timer thread start, the interval begins now.
                liftIO yield
                return
                    $ Partial
                    $ TakeIntervalState takeIntervalYieldCount ref tid s
        Done b -> return $ Done b

-- | @takeInterval n fold@ uses @fold@ to fold the inputs that arrive before
-- the specified interval @n@ in seconds has passed. No input is folded if the
-- interval is zero, negative or NaN.
--
-- The interval begins when the fold is initialized.
--
-- An input is folded only if it arrives before the end of the interval. The
-- fold cannot stop on its own at the end of the interval, it stops when the
-- first input arrives after that, or when @fold@ stops. The input that arrives
-- after the end of the interval is discarded, see 'takeInterval_' to fold it
-- instead.
--
-- For example, if no input is pushed to the fold until one hour after the end
-- of the interval, then the fold is done only on receiving that input.
--
-- >>> input = Stream.delay 0.2 $ Stream.fromList [1..10]
-- >>> Stream.fold (Fold.takeInterval 0.9 Fold.toList) input
-- [1,2,3,4,5]
--
-- A thread is forked to keep the time. It ends at the end of the interval, or
-- when the fold ends if that happens earlier. If the fold is abandoned before
-- it ends, the thread is killed when the fold is garbage collected.
--
-- /Pre-release/
--
{-# INLINE takeInterval #-}
takeInterval :: MonadIO m => Double -> Fold m a b -> Fold m a b
takeInterval n (Fold step initial extract final) =
    Fold step1 initial1 extract1 final1

    where

    initial1 = takeIntervalInitial n initial final

    step1 (TakeIntervalState i ref tid s) a = do
        when (i <= 0) $ liftIO yield
        expired <- liftIO $ readIORef ref
        if expired
        then Done <$> final s
        else do
            let i1 = if i <= 0 then takeIntervalYieldCount else i - 1
            res <- step s a
            case res of
                Partial s1 -> return $ Partial $ TakeIntervalState i1 ref tid s1
                Done b -> liftIO (killThread tid) >> return (Done b)

    extract1 (TakeIntervalState _ _ _ s) = extract s

    final1 (TakeIntervalState _ _ tid s) = liftIO (killThread tid) >> final s

-- | Like 'takeInterval' but the input that arrives after the end of the
-- interval is folded instead of being discarded, so that no input is lost when
-- the fold is used repeatedly.
--
-- An input is folded if it is requested before the end of the interval,
-- whenever it arrives: the fold stops after the first input for which the
-- interval has passed when the input has been folded.
--
-- >>> input = Stream.delay 0.2 $ Stream.fromList [1..10]
-- >>> Stream.fold (Fold.takeInterval_ 0.9 Fold.toList) input
-- [1,2,3,4,5,6]
--
-- >>> f = Fold.takeInterval_ 0.5 Fold.toList
-- >>> Stream.fold Fold.toList $ Stream.foldMany f input
-- [[1,2,3,4],[5,6,7],[8,9,10]]
--
-- /Pre-release/
--
{-# INLINE takeInterval_ #-}
takeInterval_ :: MonadIO m => Double -> Fold m a b -> Fold m a b
takeInterval_ n (Fold step initial extract final) =
    Fold step1 initial1 extract1 final1

    where

    initial1 = takeIntervalInitial n initial final

    step1 (TakeIntervalState i ref tid s) a = do
        res <- step s a
        case res of
            Partial s1 -> do
                when (i <= 0) $ liftIO yield
                expired <- liftIO $ readIORef ref
                if expired
                then Done <$> final s1
                else do
                    let i1 = if i <= 0 then takeIntervalYieldCount else i - 1
                    return $ Partial $ TakeIntervalState i1 ref tid s1
            Done b -> liftIO (killThread tid) >> return (Done b)

    extract1 (TakeIntervalState _ _ _ s) = extract s

    final1 (TakeIntervalState _ _ tid s) = liftIO (killThread tid) >> final s

-- For example, we can copy and distribute a stream to multiple folds where
-- each fold can group the input differently e.g. by one second, one minute and
-- one hour windows respectively and fold each resulting stream of folds.

-- XXX This needs to be fixed like intervalsOf in Data.Stream.Time.

-- | Group the input stream into windows of n second each using the first fold
-- and then fold the resulting groups using the second fold.
--
-- >>> intervals = Fold.intervalsOf 0.5 Fold.toList Fold.toList
-- >>> Stream.fold intervals $ Stream.delay 0.2 $ Stream.fromList [1..10]
-- [[1,2,3,4],[5,6,7],[8,9,10]]
--
-- > intervalsOf n split = many (takeInterval_ n split)
--
-- /Pre-release/
--
{-# INLINE intervalsOf #-}
intervalsOf :: MonadIO m => Double -> Fold m a b -> Fold m b c -> Fold m a c
intervalsOf n split = many (takeInterval_ n split)
