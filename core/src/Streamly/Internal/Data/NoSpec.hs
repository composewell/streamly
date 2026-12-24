{-# LANGUAGE CPP #-}
-- |
-- Module      : Streamly.Internal.Data.NoSpec
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Internal.Data.NoSpec
    (
      NoSpec (..)
    )
where

#include "fusion-annotations.h"

#ifdef FUSE_ANNOTATIONS
import GHC.Exts (SpecConstrAnnotation(..))
#endif

-- GHC does not accept {-# ANN type [] NoSpecConstr #-}, and an annotation on a
-- type applies to all its uses. This newtype disables SpecConstr on one field
-- of a state.
--
-- Do not wrap NoSpec in another newtype. The two newtypes become one cast in
-- Core, and SpecConstr looks for the annotation only on the type of the cast,
-- which is then the outer newtype, so NoSpec has no effect.
--
-- A type with constructors for the first few elements of a list, and NoSpec
-- for the rest, specializes the loop for short lists. It makes loops over two
-- or three streams about 10 times faster, but the states of the inner stream
-- and nested uses multiply the copies of the loop. Prefer combinators made for
-- a few streams, such as 'interleave'. Otherwise, check the compile time with
-- an interleave of two enumerations as the inner stream and with two and three
-- nested uses. See InterleaveEachState in Streamly.Internal.Data.Producer.

ANN_TYPE(NoSpec,NoSpecConstr)
-- | A field of the state of a loop on which SpecConstr does not specialize
-- the loop.
--
-- SpecConstr copies the loop for each known shape of its state, and the SPEC
-- argument of our loops removes the limit on the number of copies. Use this
-- type for a list in the state, and for a state that is stored while another
-- one runs. Otherwise they multiply the copies, usually without making the
-- loop faster.
newtype NoSpec a = NoSpec { getNoSpec :: a }
