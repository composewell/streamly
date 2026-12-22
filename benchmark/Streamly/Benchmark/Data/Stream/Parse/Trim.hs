-- |
-- Module      : Stream.Parse.Trim
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

module Stream.Parse.Trim (benchmarks) where

import Data.Char (ord)
import Data.Word (Word8)
import System.IO (Handle)
import Streamly.Internal.Data.Array (Array)

import qualified Streamly.Internal.Data.Array as Array
import qualified Streamly.Internal.Data.Fold as Fold
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.FileSystem.Handle as Handle

import Test.Tasty.Bench (Benchmark)
import Streamly.Benchmark.Common
import Streamly.Benchmark.Common.Handle

-------------------------------------------------------------------------------
-- Trimming transformations
-------------------------------------------------------------------------------

toarr :: String -> Array Word8
toarr = Array.fromList . map (fromIntegral . ord)

dropMatches :: String -> Handle -> IO Int
dropMatches str inh =
    Stream.fold Fold.length
        $ Stream.dropMatches (toarr str)
        $ Handle.read inh

replaceMatches :: String -> Handle -> IO Int
replaceMatches str inh =
    Stream.fold Fold.length
        $ Stream.replaceMatches (toarr str) (toarr "xy")
        $ Handle.read inh

dropSuffix :: String -> Handle -> IO Int
dropSuffix str inh =
    Stream.fold Fold.length
        $ Stream.dropSuffix (toarr str)
        $ Handle.read inh

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

-- The patterns use the single element, word and Karp-Rabin code paths, as in
-- the split benchmarks of CrossModule.Split.
benchmarks :: BenchEnv -> [(SpaceComplexity, Benchmark)]
benchmarks env =
      [ (SpaceO_1, mkBench "dropMatches single lf" env $ \inh _ ->
            dropMatches "\n" inh)
      , (SpaceO_1, mkBench "dropMatches word crlf" env $ \inh _ ->
            dropMatches "\r\n" inh)
      , (SpaceO_1, mkBench "dropMatches KR abcdefghi" env $ \inh _ ->
            dropMatches "abcdefghi" inh)
      , (SpaceO_1, mkBench "replaceMatches single lf" env $ \inh _ ->
            replaceMatches "\n" inh)
      , (SpaceO_1, mkBench "replaceMatches word crlf" env $ \inh _ ->
            replaceMatches "\r\n" inh)
      , (SpaceO_1, mkBench "replaceMatches KR abcdefghi" env $ \inh _ ->
            replaceMatches "abcdefghi" inh)
      , (SpaceO_1, mkBench "dropSuffix single lf" env $ \inh _ ->
            dropSuffix "\n" inh)
      , (SpaceO_1, mkBench "dropSuffix word crlf" env $ \inh _ ->
            dropSuffix "\r\n" inh)
      , (SpaceO_1, mkBench "dropSuffix KR abcdefghi" env $ \inh _ ->
            dropSuffix "abcdefghi" inh)
      ]
