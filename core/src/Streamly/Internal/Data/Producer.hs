-- |
-- Module      : Streamly.Internal.Data.Producer
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
-- Combinators on stream transition functions of type
-- @s -> m (Step s a)@. These are shared by the @Stream@ and @Unfold@
-- step functions.

module Streamly.Internal.Data.Producer
    (
      CrossApplyState(..)
    , CrossApplyFstState(..)
    , CrossState(..)
    , FairCrossState(..)
    , TupleState(..)
    , EnumState(..)
    , EnumStateUp(..)
    , ConcatState(..)
    , InterleaveState(..)
    , InterleaveEachState(..)
    , ZipState(..)
    , ConcatMapReaderState(..)
    , ConcatMapState(..)
    , InnerStream(..)
    , concatMapReaderM
    , concatMapM
    , unfoldEach
    , unfoldEachInterleave
    , interleave
    , zipWithM
    , crossApply
    , crossApplyFst
    , crossApplySnd
    , crossWithM
    , fairCrossWithM
    , fromEffect
    , functionM
    , fromList
    , fromTuple
    , mapM
    , mapMaybeM
    , takeWhileM
    , takeEndByM
    , unfoldrM
    , enumerateFromStepRealFloat
    , enumerateFromStep
    , enumerateFromThenTo
    , enumerateUpFromThenTo
    , EnumToState(..)
    , enumerateFromTo
    , enumerateDownFromTo
    , enumerateDownFromThenTo
    )
where

#include "fusion-annotations.h"
#include "inline.hs"

import Data.Functor ((<&>))
import Data.Ord (Down(..))
#ifdef FUSE_ANNOTATIONS
import Fusion.Plugin.Types (Fuse(..))
#endif
import Streamly.Internal.Data.NoSpec (NoSpec(..))
import Streamly.Internal.Data.Stream.Step (Step(..))

import Prelude hiding (mapM)

-- | A stream transition: given the current state, produce the next 'Step'.
-- The state type @a@ is also the type carried inside 'Step', so a 'Yield'
-- delivers a new value alongside the updated state.
type Producer m a b = a -> m (Step a b)

-- | State of a cross-apply style producer. @x@ is the seed from which the
-- inner producer's state is (re)injected for every element of the outer
-- producer. We store the first-order @x@ seed rather than the injection
-- action @m s2@ so that the inner injection stays a known, statically inlined
-- call and the loop state remains unboxable (storing @m s2@ here defeats
-- fusion and forces per-element allocation).
data CrossApplyState x s1 s2 a b =
      CrossApplyOuter x s1
    | CrossApplyInner x (a -> b) s1 s2

-- | State for 'crossApplyFst'. The inner constructor stores the outer
-- producer's value @b@ /directly/ so that it can be re-yielded for each element
-- of the inner producer as a loop-invariant value. Storing a function
-- (@const b@) here instead would force a per-element PAP application in the hot
-- inner loop and defeat the hoisting the original yielded value gets.
data CrossApplyFstState x s1 s2 b =
      CrossApplyFstOuter x s1
    | CrossApplyFstInner x b s1 s2

data TupleState a = TupleBoth a a | TupleOne a | TupleNone

-- | Build a single element 'Producer' from an effect. The 'Bool' state is
-- 'True' before the effect is run and 'False' after, when the producer stops.
{-# INLINE_LATE fromEffect #-}
fromEffect :: Applicative m => m b -> Producer m Bool b
fromEffect m True  = (`Yield` False) <$> m
fromEffect _ False = pure Stop

-- | Lift a monadic function into a single element 'Producer'.
{-# INLINE_LATE functionM #-}
functionM :: Applicative m => (a -> m b) -> Producer m (Maybe a) b
functionM f (Just x) = (`Yield` Nothing) <$> f x
functionM _ Nothing = pure Stop

{-# INLINE_LATE fromTuple #-}
fromTuple :: Applicative m => Producer m (TupleState a) a
fromTuple (TupleBoth x y) = pure $ Yield x (TupleOne y)
fromTuple (TupleOne y) = pure $ Yield y TupleNone
fromTuple TupleNone = pure Stop

{-# INLINE_LATE fromList #-}
fromList :: Applicative m => Producer m [a] a
fromList (x:xs) = pure $ Yield x xs
fromList [] = pure Stop

{-# INLINE_LATE crossApply #-}
crossApply
    :: Monad m
    => (x -> m s2)
    -> Producer m s1 (a -> b)
    -> Producer m s2 a
    -> Producer m (CrossApplyState x s1 s2 a b) b
crossApply inject2 step1 _ (CrossApplyOuter seed st) = do
    r <- step1 st
    case r of
        Yield f s -> do
            s2 <- inject2 seed
            return $ Skip (CrossApplyInner seed f s s2)
        Skip s -> return $ Skip (CrossApplyOuter seed s)
        Stop -> return Stop
crossApply _ _ step2 (CrossApplyInner seed f os st) = do
    r <- step2 st
    return $ case r of
        Yield a s -> Yield (f a) (CrossApplyInner seed f os s)
        Skip s -> Skip (CrossApplyInner seed f os s)
        Stop -> Skip (CrossApplyOuter seed os)

-- | Outer product discarding the second (inner) element. For each element of
-- the first producer the entire second producer is run, yielding the first
-- producer's element each time.
{-# INLINE_LATE crossApplyFst #-}
crossApplyFst
    :: Monad m
    => (x -> m s2)
    -> Producer m s1 b
    -> Producer m s2 a
    -> Producer m (CrossApplyFstState x s1 s2 b) b
crossApplyFst inject2 step1 _ (CrossApplyFstOuter seed st) = do
    r <- step1 st
    case r of
        Yield b s -> do
            s2 <- inject2 seed
            return $ Skip (CrossApplyFstInner seed b s s2)
        Skip s -> return $ Skip (CrossApplyFstOuter seed s)
        Stop -> return Stop
crossApplyFst _ _ step2 (CrossApplyFstInner seed b os st) = do
    r <- step2 st
    return $ case r of
        Yield _ s -> Yield b (CrossApplyFstInner seed b os s)
        Skip s -> Skip (CrossApplyFstInner seed b os s)
        Stop -> Skip (CrossApplyFstOuter seed os)

-- | Outer product discarding the first (outer) element. For each element of
-- the first producer the entire second producer is run, yielding the second
-- producer's elements.
{-# INLINE_LATE crossApplySnd #-}
crossApplySnd
    :: Monad m
    => (x -> m s2)
    -> Producer m s1 a
    -> Producer m s2 b
    -> Producer m (CrossApplyState x s1 s2 b b) b
crossApplySnd inject2 step1 _ (CrossApplyOuter seed st) = do
    r <- step1 st
    case r of
        Yield _ s -> do
            s2 <- inject2 seed
            return $ Skip (CrossApplyInner seed id s s2)
        Skip s -> return $ Skip (CrossApplyOuter seed s)
        Stop -> return Stop
crossApplySnd _ _ step2 (CrossApplyInner seed f os st) = do
    r <- step2 st
    return $ case r of
        Yield a s -> Yield (f a) (CrossApplyInner seed f os s)
        Skip s -> Skip (CrossApplyInner seed f os s)
        Stop -> Skip (CrossApplyOuter seed os)

data CrossState x s1 s2 b =
      CrossOuter x s1
    | CrossInner x b s1 s2

-- | Cross product (vector or cartesian product) of two producers using a
-- monadic combining function. For each element of the first (outer) producer
-- the entire second (inner) producer is run, combining the outer element with
-- each inner element.
{-# INLINE_LATE crossWithM #-}
crossWithM
    :: Monad m
    => (b -> c -> m d)
    -> (x -> m s2)
    -> Producer m s1 b
    -> Producer m s2 c
    -> Producer m (CrossState x s1 s2 b) d
crossWithM _ inject2 step1 _ (CrossOuter seed st) = do
    r <- step1 st
    case r of
        Yield b s -> do
            s2 <- inject2 seed
            return $ Skip (CrossInner seed b s s2)
        Skip s -> return $ Skip (CrossOuter seed s)
        Stop -> return Stop
crossWithM f _ _ step2 (CrossInner seed b os st) = do
    r <- step2 st
    case r of
        Yield c s -> f b c >>= \d -> return $ Yield d (CrossInner seed b os s)
        Skip s -> return $ Skip (CrossInner seed b os s)
        Stop -> return $ Skip (CrossOuter seed os)

data FairCrossState x s1 i =
      FairCrossInit x s1 ([i] -> [i])
    | FairCrossNext x (NoSpec s1) ([i] -> [i]) (NoSpec [i])
    | FairCrossDrain ([i] -> [i]) (NoSpec [i])

-- | Like 'crossWithM' but interleaves the inner producers fairly: it advances
-- every live inner producer by one step in a round before injecting the next
-- outer element, instead of running each inner producer to completion.
{-# INLINE_LATE fairCrossWithM #-}
fairCrossWithM
    :: Monad m
    => (b -> c -> m d)
    -> (x -> m s2)
    -> Producer m s1 b
    -> Producer m s2 c
    -> Producer m (FairCrossState x s1 (b, s2)) d
fairCrossWithM _ inject2 step1 _ (FairCrossInit seed o ls) = do
    r <- step1 o
    case r of
        Yield b o1 -> do
            i <- inject2 seed
            let ls1 = NoSpec (ls [(b, i)])
            i `seq` return (Skip (FairCrossNext seed (NoSpec o1) id ls1))
        Skip o1 -> return $ Skip (FairCrossInit seed o1 ls)
        Stop -> return $ Skip (FairCrossDrain id (NoSpec (ls [])))
fairCrossWithM _ _ _ _ (FairCrossNext seed (NoSpec o) ys (NoSpec [])) =
    return $ Skip (FairCrossInit seed o ys)
fairCrossWithM f _ _ step2 (FairCrossNext seed o ys (NoSpec ((b, st):ls))) = do
    r <- step2 st
    case r of
        Yield c s ->
            f b c >>= \d ->
                return
                    $ Yield d
                    $ FairCrossNext seed o (ys . ((b, s) :)) (NoSpec ls)
        Skip s ->
            return $ Skip (FairCrossNext seed o ys (NoSpec ((b, s) : ls)))
        Stop -> return $ Skip (FairCrossNext seed o ys (NoSpec ls))
fairCrossWithM _ _ _ _ (FairCrossDrain ys (NoSpec [])) =
    case ys [] of
        [] -> return Stop
        xs -> return $ Skip (FairCrossDrain id (NoSpec xs))
fairCrossWithM f _ _ step2 (FairCrossDrain ys (NoSpec ((b, st):ls))) = do
    r <- step2 st
    case r of
        Yield c s ->
            f b c >>= \d ->
                return $ Yield d (FairCrossDrain (ys . ((b, s) :)) (NoSpec ls))
        Skip s -> return $ Skip (FairCrossDrain ys (NoSpec ((b, s) : ls)))
        Stop -> return $ Skip (FairCrossDrain ys (NoSpec ls))

-- | An inner producer of a 'concatMapM' bundling its step function with its
-- current state. It is the existential package that allows the dynamically
-- generated inner stream to be stored in the loop state of 'concatMapM'.
data InnerStream m c = forall s. InnerStream (s -> m (Step s c)) s

-- | State of a 'concatMapM' producer. @x@ is the seed carried for the whole
-- loop (used to (re)generate the inner producer for each outer element), @s1@
-- is the outer producer's state.
data ConcatMapState m c s1 =
      ConcatMapOuter s1
    | ConcatMapInner s1 (InnerStream m c)

-- | Map an inner-producer generating action to each element of the outer
-- producer and flatten the results into a single stream. The supplied function
-- is given the loop seed @x@ along with the outer element so that the inner
-- producer can be (re)generated from the seed.
{-# INLINE_LATE concatMapM #-}
concatMapM
    :: Monad m
    => (b -> m (InnerStream m c))
    -> Producer m s1 b
    -> Producer m (ConcatMapState m c s1) c
concatMapM f step1 =
    \case
        (ConcatMapOuter st) -> do
            r <- step1 st
            case r of
                Yield b s -> do
                    stream <- f b
                    return $ Skip (ConcatMapInner s stream)
                Skip s -> return $ Skip (ConcatMapOuter s)
                Stop -> return Stop
        (ConcatMapInner ost (InnerStream istep ist)) -> do
            r <- istep ist
            return $ case r of
                Yield x s -> Yield x (ConcatMapInner ost (InnerStream istep s))
                Skip s -> Skip (ConcatMapInner ost (InnerStream istep s))
                Stop -> Skip (ConcatMapOuter ost)

-- Note: Using the following type does not make any perf difference.
--
-- data ConcatMapState m b s1 x =
--       ConcatMapOuter x s1
--     | ConcatMapInner x s1 (Producer.InnerStream m b)

-- | State of a 'concatMapM' producer. @x@ is the seed carried for the whole
-- loop (used to (re)generate the inner producer for each outer element), @s1@
-- is the outer producer's state.
data ConcatMapReaderState m c x s1 =
      ConcatMapReaderOuter x s1
    | forall s. ConcatMapReaderInner x s1 (s -> m (Step s c)) s

-- NOTE: this is essentially concatMap with ReaderT environment.

-- | Map an inner-producer generating action to each element of the outer
-- producer and flatten the results into a single stream. The supplied function
-- is given the loop seed @x@ along with the outer element so that the inner
-- producer can be (re)generated from the seed.
{-# INLINE_LATE concatMapReaderM #-}
concatMapReaderM
    :: Monad m
    => (x -> b -> m (InnerStream m c))
    -> Producer m s1 b
    -> Producer m (ConcatMapReaderState m c x s1) c
concatMapReaderM f step1 =
    \case
        (ConcatMapReaderOuter seed st) -> do
            r <- step1 st
            case r of
                Yield b s -> do
                    InnerStream istep ist <- f seed b
                    return $ Skip (ConcatMapReaderInner seed s istep ist)
                Skip s -> return $ Skip (ConcatMapReaderOuter seed s)
                Stop -> return Stop
        (ConcatMapReaderInner seed ost istep ist) -> do
            r <- istep ist
            return $ case r of
                Yield x s -> Yield x (ConcatMapReaderInner seed ost istep s)
                Skip s -> Skip (ConcatMapReaderInner seed ost istep s)
                Stop -> Skip (ConcatMapReaderOuter seed ost)

-- | State of an 'unfoldEach' producer. @s1@ is the outer producer's state and
-- @s2@ the inner producer's state which is re-injected from each outer element.
data ConcatState s1 s2 = ConcatOuter s1 | ConcatInner s1 s2

-- | Run the inner producer for every element of the outer producer and flatten
-- the results into a single stream. Unlike 'concatMapM' the inner producer is
-- the same statically known producer for every outer element; only its state is
-- (re)injected from the outer element via the supplied action.
{-# INLINE_LATE unfoldEach #-}
unfoldEach
    :: Monad m
    => (b -> m s2)
    -> Producer m s1 b
    -> Producer m s2 c
    -> Producer m (ConcatState s1 s2) c
unfoldEach inject2 step1 _ (ConcatOuter st) = do
    r <- step1 st
    case r of
        Yield b s -> do
            i <- inject2 b
            i `seq` return (Skip (ConcatInner s i))
        Skip s    -> return $ Skip (ConcatOuter s)
        Stop      -> return Stop
unfoldEach _ _ step2 (ConcatInner ost ist) = do
    r <- step2 ist
    return $ case r of
        Yield x s -> Yield x (ConcatInner ost s)
        Skip s    -> Skip (ConcatInner ost s)
        Stop      -> Skip (ConcatOuter ost)

-- | State of an 'unfoldEachInterleave' producer. @o@ is the outer producer's
-- state and @i@ an inner producer's state. The inner producer that runs next
-- is a separate field, and the lists hold the other live inner producers. In
-- 'InterleaveDrain', the first list has the producers that are yet to run in
-- this round and the second list has those that have run. The next round
-- starts from the head of the second list, so the traversal direction is
-- reversed in each round (a boustrophedon walk) and no per-round reversal or
-- difference-list closure is needed.
data InterleaveEachState o i =
      -- Without NoSpec, SpecConstr copies the loop for each known length of
      -- the two lists, and a simple fold can take minutes and too much memory
      -- to compile.
      --
      -- Do not replace the lists with a type that has constructors for zero,
      -- one and two elements, to specialize the loop for a few inner
      -- producers. That was tried. It makes the interleaving of two or three
      -- producers many times faster, but it copies the loop for each pair of
      -- constructors, and the copies multiply when the combinator is nested.
      -- An interleaving nested three times did not compile in a reasonable
      -- time. Use 'interleave' for two producers.
      InterleaveOuter o (NoSpec [i])
    | InterleaveInner o i (NoSpec [i])
    | InterleaveDrain i (NoSpec [i]) (NoSpec [i])

-- | Run the inner producer for every element of the outer producer, like
-- 'unfoldEach', but interleave the inner producers breadth-first instead of
-- concatenating them: advance each live inner producer by one step in a round
-- before moving on to the next. After the outer producer is exhausted the
-- direction of traversal is reversed at each end, alternating the order on
-- successive rounds. The same statically known inner producer is used for every
-- outer element; only its state is (re)injected from the outer element via the
-- supplied action.
{-# INLINE_LATE unfoldEachInterleave #-}
unfoldEachInterleave
    :: Monad m
    => (b -> m s2)
    -> Producer m s1 b
    -> Producer m s2 c
    -> Producer m (InterleaveEachState s1 s2) c
unfoldEachInterleave inject2 step1 _ (InterleaveOuter o ls) = do
    r <- step1 o
    case r of
        Yield a o1 -> do
            i <- inject2 a
            i `seq` return (Skip (InterleaveInner o1 i ls))
        Skip o1 -> return $ Skip (InterleaveOuter o1 ls)
        Stop ->
            return $ case ls of
                NoSpec [] -> Stop
                NoSpec (i : is) ->
                    Skip (InterleaveDrain i (NoSpec is) (NoSpec []))

unfoldEachInterleave _ _ step2 (InterleaveInner o st (NoSpec ls)) = do
    r <- step2 st
    return $ case r of
        Yield x s -> Yield x (InterleaveOuter o (NoSpec (s : ls)))
        Skip s    -> Skip (InterleaveInner o s (NoSpec ls))
        Stop      -> Skip (InterleaveOuter o (NoSpec ls))

unfoldEachInterleave
    _ _ step2 (InterleaveDrain st (NoSpec ls) (NoSpec rs)) = do
    r <- step2 st
    return $ case r of
        Yield x s ->
            Yield x $ case ls of
                i : is -> InterleaveDrain i (NoSpec is) (NoSpec (s : rs))
                [] -> InterleaveDrain s (NoSpec rs) (NoSpec [])
        Skip s -> Skip (InterleaveDrain s (NoSpec ls) (NoSpec rs))
        Stop ->
            case ls of
                i : is -> Skip (InterleaveDrain i (NoSpec is) (NoSpec rs))
                [] ->
                    case rs of
                        i : is ->
                            Skip (InterleaveDrain i (NoSpec is) (NoSpec []))
                        [] -> Stop

-- | State of an 'interleave' producer. @s1@ and @s2@ are the states of the two
-- producers being interleaved. We alternate stepping the first and the second
-- producer; once one of them stops we switch to a state that drains only the
-- other.
data InterleaveState s1 s2 =
      InterleaveFirst s1 s2
    | InterleaveSecond s1 s2
    | InterleaveSecondOnly s2
    | InterleaveFirstOnly s1

-- | Interleave the elements produced by two producers, yielding one element
-- from each alternately, starting from the first. When one producer stops, the
-- remaining elements of the other are emitted. Both producers are completely
-- exhausted.
{-# INLINE_LATE interleave #-}
interleave
    :: Monad m
    => Producer m s1 c
    -> Producer m s2 c
    -> Producer m (InterleaveState s1 s2) c
interleave step1 _ (InterleaveFirst st1 st2) = do
    r <- step1 st1
    return $ case r of
        Yield a s -> Yield a (InterleaveSecond s st2)
        Skip s    -> Skip (InterleaveFirst s st2)
        Stop      -> Skip (InterleaveSecondOnly st2)
interleave _ step2 (InterleaveSecond st1 st2) = do
    r <- step2 st2
    return $ case r of
        Yield a s -> Yield a (InterleaveFirst st1 s)
        Skip s    -> Skip (InterleaveSecond st1 s)
        Stop      -> Skip (InterleaveFirstOnly st1)
interleave step1 _ (InterleaveFirstOnly st1) = do
    r <- step1 st1
    return $ case r of
        Yield a s -> Yield a (InterleaveFirstOnly s)
        Skip s    -> Skip (InterleaveFirstOnly s)
        Stop      -> Stop
interleave _ step2 (InterleaveSecondOnly st2) = do
    r <- step2 st2
    return $ case r of
        Yield a s -> Yield a (InterleaveSecondOnly s)
        Skip s    -> Skip (InterleaveSecondOnly s)
        Stop      -> Stop

-- | State of a 'zipWithM' producer. In 'ZipFirst' we pull the next element from
-- the first producer; in 'ZipSecond' we hold that buffered element @b@ and pull
-- from the second producer to zip with it.
data ZipState s1 s2 b = ZipFirst s1 s2 | ZipSecond s1 s2 b

-- | Zip the elements produced by two producers using a monadic zip function.
-- The first producer is advanced to get an element, then the second is advanced
-- and the two elements are combined. Stops as soon as either producer stops.
{-# INLINE_LATE zipWithM #-}
zipWithM
    :: Monad m
    => (b -> c -> m d)
    -> Producer m s1 b
    -> Producer m s2 c
    -> Producer m (ZipState s1 s2 b) d
zipWithM _ step1 _ (ZipFirst s1 s2) = do
    r <- step1 s1
    return $ case r of
        Yield x s -> Skip (ZipSecond s s2 x)
        Skip s    -> Skip (ZipFirst s s2)
        Stop      -> Stop
zipWithM f _ step2 (ZipSecond s1 s2 x) = do
    r <- step2 s2
    case r of
        Yield y s -> do
            z <- f x y
            return $ Yield z (ZipFirst s1 s)
        Skip s -> return $ Skip (ZipSecond s1 s x)
        Stop   -> return Stop

{-# INLINE_LATE mapM #-}
mapM :: Monad m => (b -> m c) -> Producer m s b -> Producer m s c
mapM f step1 st = do
    r <- step1 st
    case r of
        Yield x s -> do
            b <- f x
            return $ Yield b s
        Skip s -> return (Skip s)
        Stop   -> return Stop

{-# INLINE_LATE mapMaybeM #-}
mapMaybeM :: Monad m
    => (b -> m (Maybe c)) -> Producer m s b -> Producer m s c
mapMaybeM f step1 st = do
    r <- step1 st
    case r of
        Yield x s -> do
            b <- f x
            return $ case b of
                Just c  -> Yield c s
                Nothing -> Skip s
        Skip s -> return (Skip s)
        Stop   -> return Stop

{-# INLINE_LATE takeWhileM #-}
takeWhileM :: Monad m
    => (b -> m Bool) -> Producer m s b -> Producer m s b
takeWhileM f step1 st = do
    r <- step1 st
    case r of
        Yield x s -> do
            b <- f x
            return $ if b then Yield x s else Stop
        Skip s -> return (Skip s)
        Stop   -> return Stop

-- | Like 'takeWhileM' but takes and includes the element on which the
-- predicate succeeds, then stops on the following step. The @Maybe s@ state
-- is 'Nothing' once the matching element has been yielded, so that the next
-- step can stop the producer.
{-# INLINE_LATE takeEndByM #-}
takeEndByM :: Monad m
    => (b -> m Bool) -> Producer m s b -> Producer m (Maybe s) b
takeEndByM f step1 (Just st) = do
    r <- step1 st
    case r of
        Yield x s -> do
            b <- f x
            return $
                if not b
                then Yield x (Just s)
                else Yield x Nothing
        Skip s -> return $ Skip (Just s)
        Stop   -> return Stop
takeEndByM _ _ Nothing = return Stop

-- | Build a 'Producer' from a /monadic/ step function that generates the next
-- element and the next seed value from the current seed value. It is invoked
-- until it returns 'Nothing'.
{-# INLINE_LATE unfoldrM #-}
unfoldrM :: Applicative m => (a -> m (Maybe (b, a))) -> Producer m a b
unfoldrM next a =
    next a <&> \case
        Just (b, a1) -> Yield b a1
        Nothing -> Stop

-- | 'Producer' for enumerating starting from @from@, incrementing by
-- @stride@ every time. The state @(from, stride, i)@ carries the counter
-- @i@ used to compute @from + i * stride@ on each step; @from@ and @stride@
-- are threaded through unchanged.
--
-- For floating point numbers if the increment is less than the precision then
-- it just gets lost. Therefore we cannot always increment it correctly by just
-- repeated addition.
-- 9007199254740992 + 1 + 1 :: Double => 9.007199254740992e15
-- 9007199254740992 + 2     :: Double => 9.007199254740994e15
--
-- Instead we accumulate the increment counter and compute the increment
-- every time before adding it to the starting number.
--
-- This is numerically stable, for that it enumertaes using multiplication
-- instead of repeated addition, therefore, it is slower than it needs to be
-- for non-floating precision types.
--
-- This is not overflow safe.
{-# INLINE_LATE enumerateFromStepRealFloat #-}
enumerateFromStepRealFloat :: (Applicative m, RealFloat a) => Producer m (a, a, a) a
enumerateFromStepRealFloat (from, stride, i) =
    -- Note that the counter "i" is the same type as the type being enumerated.
    -- It may overflow, for example, if we are enumerating Word8, after 255 the
    -- counter will become 0, but the overflow does not affect the enumeration
    -- behavior.
    let !next = from + i * stride
        !i1 = i + 1
     in pure $ Yield next (from, stride, i1)

-- | 'Producer' for enumerating integrals starting from @x@, incrementing by
-- a constant @stride@ every time. The state @(x, stride)@ carries the
-- current value and the stride, which is threaded through unchanged.
--
-- This is faster than the stable version because we do not need to worry about
-- numerical stability, therefore, can do it by repeated addition. Do not use
-- this for floating point types if numerical stability is required.
--
-- This is not overflow safe.
{-# INLINE_LATE enumerateFromStep #-}
enumerateFromStep :: (Applicative m, Num a) => Producer m (a, a) a
enumerateFromStep (x, stride) =
    let !next = x + stride
     in pure $ Yield x (next, stride)

-- | State for 'enumerateFromThenToIntegral'. @EnumInit from next to@ is the
-- starting state carrying the arguments; it transitions to 'EnumYieldUpward'
-- or 'EnumYieldDownward', which carry the current value, the stride and the
-- limit checked before each step, so that the step cannot overflow past the
-- bound. 'EnumYieldUpward' carries @next - from@ and @to - stride@,
-- 'EnumYieldDownward' carries @from - next@ and @to + stride@.
ANN_TYPE(EnumState,Fuse)
data EnumState a =
      EnumInit a a a
    | EnumYieldUpward a a a
    | EnumYieldDownward a a a
    | EnumSingle a
    | EnumStop

-- | 'Producer' for enumerating an 'Integral' type in steps up to a given
-- limit. @EnumInit from next to@ generates a finite stream whose first
-- element is @from@, the second element is @next@ and the successive
-- elements are in increments of @next - from@ up to @to@.
--
-- This is not numerically stable for floating point numbers as it enumerates
-- by repeated addition.
--
-- This is overflow safe.
{-# INLINE_LATE enumerateFromThenTo #-}
enumerateFromThenTo ::
    (Applicative m, Num a, Ord a) => Producer m (EnumState a) a
enumerateFromThenTo (EnumInit from next to) =
    pure $
        if next >= from
        then
            if to < next
            then
                if to < from
                then Stop
                else Skip (EnumSingle from)
            else -- from <= next <= to
                let !stride = next - from
                in Skip $ EnumYieldUpward from stride (to - stride)
        else
            if to > next
            then
                if to > from
                then Stop
                else Skip (EnumSingle from)
            else -- from >= next >= to
                -- Use a positive stride, next - from would underflow for
                -- unsigned types like Natural.
                let !stride = from - next
                in Skip $ EnumYieldDownward from stride (to + stride)
enumerateFromThenTo (EnumYieldUpward x stride toMinus) =
    pure $
        if x <= toMinus
        then
            let !next = x + stride
             in Yield x $ EnumYieldUpward next stride toMinus
        else Skip (EnumSingle x)
enumerateFromThenTo (EnumYieldDownward x stride toPlus) =
    pure $
        if x >= toPlus
        then
            let !next = x - stride
             in Yield x $ EnumYieldDownward next stride toPlus
        else Skip (EnumSingle x)
enumerateFromThenTo (EnumSingle x) = pure $ Yield x EnumStop
enumerateFromThenTo EnumStop = pure Stop

-- | State for 'enumerateUpFromThenToIntegral'. Same as 'EnumState' but
-- without the downward direction, since the function only ever moves
-- upward.
ANN_TYPE(EnumStateUp,Fuse)
data EnumStateUp a =
      EnumUpInit a a a
    | EnumUpYield a a a
    | EnumUpStop

-- | Like 'enumerateFromThenTo' but a simplified version that only
-- works in the upward direction i.e. it assumes @next >= from@. The
-- generated stream's first element is @from@, the second element is @next@
-- and the successive elements are in increments of @next - from@ up to
-- @to@.
{-# INLINE_LATE enumerateUpFromThenTo #-}
enumerateUpFromThenTo ::
    (Applicative m, Num a, Ord a) => Producer m (EnumStateUp a) a
enumerateUpFromThenTo (EnumUpInit from next to) =
    pure $
        if next < from
        then Stop
        else
            if to < next
            then
                if to < from
                then Stop
                else Yield from EnumUpStop
            else -- from <= next <= to
                let !stride = next - from
                in Skip $ EnumUpYield from stride (to - stride)
enumerateUpFromThenTo (EnumUpYield x stride toMinus) =
    pure $
        if x <= toMinus
        then
            let !next = x + stride
             in Yield x $ EnumUpYield next stride toMinus
        else Yield x EnumUpStop
enumerateUpFromThenTo EnumUpStop = pure Stop

-- | Like 'enumerateDownFromThenTo' but enumerates in decreasing order.
--
-- If this works correctly then it is a proof that enumerateUpFromThenTo is
-- mathematically correct.
enumerateDownFromThenTo ::
    (Applicative m, Num a, Ord a)
    => Producer m (EnumStateUp (Down a)) a
enumerateDownFromThenTo s = fmap (fmap getDown) (enumerateUpFromThenTo s)

-- This has one less item to thread around in the state compared to fromThenTo
ANN_TYPE(EnumToState,Fuse)
data EnumToState a =
      EnumToInit a a
    | EnumToYield !a !a
    | EnumToStop

-- The loop continues while x <= to - 1, which is the same as x + 1 <= to, so
-- the last element does not exceed "to" even when "to - from" is not a whole
-- number, e.g. for Double, Ratio or Fixed values. A single comparison per
-- element is needed.
--
-- from + 1 cannot overflow because from < to. to - 1 cannot underflow (e.g.
-- for Natural) because from + 1 <= to.
{-# INLINE_LATE enumerateFromTo #-}
enumerateFromTo ::
    (Applicative m, Num a, Ord a) => Producer m (EnumToState a) a
enumerateFromTo (EnumToInit from to) =
    pure $
        if to <= from
        then if to < from then Stop else Yield from EnumToStop
        else
            let !next = from + 1
             in if next > to
                then Yield from EnumToStop
                else Skip $ EnumToYield from (to - 1)
enumerateFromTo (EnumToYield x toMinus) =
    pure $
        if x <= toMinus
        then Yield x (EnumToYield (x + 1) toMinus)
        -- Note: Usually multiple yields are problematic for fusion, but only
        -- if we are looping further, for a terminal yield it is in fact better
        -- to yield here rather than skipping to another state. We used to skip
        -- to another state here and because of that equations/unfoldCross
        -- benchmark could not fuse, by moving the yield here it fused
        -- perfectly. It would be nice to investigate the root cause and make a
        -- guideline from that.
        else Yield x EnumToStop
enumerateFromTo EnumToStop = pure Stop

-- Mirror of enumerateFromTo, the loop continues while x >= to + 1. to + 1
-- cannot overflow because to < from. x - 1 cannot underflow (e.g. for
-- Natural) because x >= to + 1.
{-# INLINE_LATE enumerateDownFromTo #-}
enumerateDownFromTo ::
    (Applicative m, Num a, Ord a) => Producer m (EnumToState a) a
enumerateDownFromTo (EnumToInit from to) =
    pure $
        if to >= from
        then if to > from then Stop else Yield from EnumToStop
        else
            let !toPlus = to + 1
             in if toPlus > from
                then Yield from EnumToStop
                else Skip $ EnumToYield from toPlus
enumerateDownFromTo (EnumToYield x toPlus) =
    pure $
        if x >= toPlus
        then Yield x (EnumToYield (x - 1) toPlus)
        else Yield x EnumToStop
enumerateDownFromTo EnumToStop = pure Stop
