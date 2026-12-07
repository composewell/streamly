--
-- Module      : Main
-- Copyright   : (c) 2026 Composewell Technologies
--
-- License     : BSD3
-- Maintainer  : streamly@composewell.com

import ConcurrentCommon
import Streamly.Benchmark.Common (runWithCLIOpts, defaultStreamSize)

import qualified Streamly.Internal.Data.Stream.Prelude as Stream

moduleName :: String
moduleName = "Data.Stream.ConcurrentEagerInterleaved"

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

main :: IO ()
main =
    runWithCLIOpts
        defaultStreamSize
        (allBenchmarks
            mkEagerFairParallel
            unEagerFairParallel
            moduleName
            True
            (Stream.eager True . Stream.interleaved True))
