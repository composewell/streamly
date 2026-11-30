-- |
-- Module      : Streamly.Internal.Data.Atomics
-- Copyright   : (c) 2018-2019 Composewell Technologies
--
-- License     : BSD3
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Internal.Data.Atomics
    (
      atomicModifyIORefCAS
    , atomicModifyIORefCAS_
    , writeBarrier
    , storeLoadBarrier

    -- * Counter
    , Counter
    , newCounter
    , readCounter
    , incrCounter_
    , incrCounter
    )
where

import Data.IORef (IORef)
#if defined(javascript_HOST_ARCH)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
#else
import Data.IORef (atomicModifyIORef)
import qualified Data.Atomics as A
import qualified Data.Atomics.Counter as C
#endif

#if !defined(javascript_HOST_ARCH)

-- XXX Does it make sense to have replacements for atomicModifyIORef etc. on a
-- single threaded system.
--
-- Slightly faster version of CAS. Gained some improvement by avoiding the use
-- of "evaluate" because we know we do not have exceptions in fn.
{-# INLINE atomicModifyIORefCAS #-}
atomicModifyIORefCAS :: IORef a -> (a -> (a,b)) -> IO b
atomicModifyIORefCAS ref fn = do
    tkt <- A.readForCAS ref
    loop tkt retries

    where

    retries = 25 :: Int
    loop _   0     = atomicModifyIORef ref fn
    loop old tries = do
        let (new, result) = fn $ A.peekTicket old
        (success, tkt) <- A.casIORef ref old new
        if success
        then return result
        else loop tkt (tries - 1)

{-# INLINE atomicModifyIORefCAS_ #-}
atomicModifyIORefCAS_ :: IORef t -> (t -> t) -> IO ()
atomicModifyIORefCAS_ = A.atomicModifyIORefCAS_

{-# INLINE writeBarrier #-}
writeBarrier :: IO ()
writeBarrier = A.writeBarrier

{-# INLINE storeLoadBarrier #-}
storeLoadBarrier :: IO ()
storeLoadBarrier = A.storeLoadBarrier

-- | An unboxed 'Int' counter, updated with an atomic fetch-and-add.
newtype Counter = Counter C.AtomicCounter

{-# INLINE newCounter #-}
newCounter :: Int -> IO Counter
newCounter n = Counter <$> C.newCounter n

{-# INLINE readCounter #-}
readCounter :: Counter -> IO Int
readCounter (Counter c) = C.readCounter c

-- | Add the given value to the counter atomically.
{-# INLINE incrCounter_ #-}
incrCounter_ :: Int -> Counter -> IO ()
incrCounter_ n (Counter c) = C.incrCounter_ n c

-- | Add the given value to the counter atomically, returns the new value.
{-# INLINE incrCounter #-}
incrCounter :: Int -> Counter -> IO Int
incrCounter n (Counter c) = C.incrCounter n c

#else

{-# INLINE atomicModifyIORefCAS #-}
atomicModifyIORefCAS :: IORef a -> (a -> (a,b)) -> IO b
atomicModifyIORefCAS = atomicModifyIORef'

{-# INLINE atomicModifyIORefCAS_ #-}
atomicModifyIORefCAS_ :: IORef a -> (a -> a) -> IO ()
atomicModifyIORefCAS_ = modifyIORef'

{-# INLINE writeBarrier #-}
writeBarrier :: IO ()
writeBarrier = return ()

{-# INLINE storeLoadBarrier #-}
storeLoadBarrier :: IO ()
storeLoadBarrier = return ()

newtype Counter = Counter (IORef Int)

{-# INLINE newCounter #-}
newCounter :: Int -> IO Counter
newCounter n = Counter <$> newIORef n

{-# INLINE readCounter #-}
readCounter :: Counter -> IO Int
readCounter (Counter ref) = readIORef ref

{-# INLINE incrCounter_ #-}
incrCounter_ :: Int -> Counter -> IO ()
incrCounter_ n (Counter ref) = modifyIORef' ref (+ n)

{-# INLINE incrCounter #-}
incrCounter :: Int -> Counter -> IO Int
incrCounter n (Counter ref) = modifyIORef' ref (+ n) >> readIORef ref

#endif
