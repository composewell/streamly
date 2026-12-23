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
