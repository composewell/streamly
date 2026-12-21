-- |
-- Module      : Stream.Nesting.LogicUnfold
-- Copyright   : (c) 2018 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

-- | Solve simultaneous equations by exploring all possibilities with
-- unfolds. The benchmarks are split into modules because compiling them in
-- one module with GHC 9.14.1 exceeds the heap limit of the build.
module Stream.Nesting.LogicUnfold (benchmarks) where

import Test.Tasty.Bench (Benchmark)
import Streamly.Benchmark.Common (SpaceComplexity)

import qualified Stream.Nesting.LogicUnfold.Cross as Cross
import qualified Stream.Nesting.LogicUnfold.Each as Each

benchmarks :: Int -> [(SpaceComplexity, Benchmark)]
benchmarks size = Cross.benchmarks size ++ Each.benchmarks size
