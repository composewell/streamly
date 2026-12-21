-- |
-- Module      : Stream.Nesting.LogicUnfold.Common
-- Copyright   : (c) 2018 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

module Stream.Nesting.LogicUnfold.Common
    ( infiniteIntsUnfold
    ) where

import Streamly.Data.Unfold (Unfold)

import qualified Streamly.Internal.Data.Unfold as Unfold

{-# INLINE infiniteIntsUnfold #-}
infiniteIntsUnfold :: Monad m => Int -> Int -> Unfold m ((), ()) Int
infiniteIntsUnfold _ _ =
    Unfold.interleave
        (Unfold.supply (0 :: Int) Unfold.enumerateFrom)
        (Unfold.supply (-1) Unfold.enumerateDownFromNum)
