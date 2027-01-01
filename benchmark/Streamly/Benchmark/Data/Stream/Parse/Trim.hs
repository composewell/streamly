-- |
-- Module      : Stream.Parse.Trim
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

module Stream.Parse.Trim (benchmarks) where

import Data.Char (ord)
import Data.Word (Word8)
import Streamly.Internal.Data.Array (Array)
import System.IO (Handle)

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

{-# INLINE toarr #-}
toarr :: String -> Array Word8
toarr = Array.fromList . map (fromIntegral . ord)

{-# INLINE runDropMatches #-}
runDropMatches :: String -> Handle -> IO Int
runDropMatches str inh =
    Stream.fold Fold.length
        $ Stream.dropMatches (toarr str)
        $ Handle.read inh

{-# INLINE runReplaceMatches #-}
runReplaceMatches :: String -> Handle -> IO Int
runReplaceMatches str inh =
    Stream.fold Fold.length
        $ Stream.replaceMatches (toarr str) (toarr "xy")
        $ Handle.read inh

{-# INLINE runDropSuffix #-}
runDropSuffix :: String -> Handle -> IO Int
runDropSuffix str inh =
    Stream.fold Fold.length
        $ Stream.dropSuffix (toarr str)
        $ Handle.read inh

-- The patterns use the single element, word and Karp-Rabin code paths, as in
-- the split benchmarks of CrossModule.Split. The actions are named
-- <combinator>_<code path>.

{-# NOINLINE dropMatches_Single #-}
dropMatches_Single :: Handle -> Handle -> IO Int
dropMatches_Single inh _ = runDropMatches "\n" inh

{-# NOINLINE dropMatches_Word #-}
dropMatches_Word :: Handle -> Handle -> IO Int
dropMatches_Word inh _ = runDropMatches "\r\n" inh

{-# NOINLINE dropMatches_KarpRabin #-}
dropMatches_KarpRabin :: Handle -> Handle -> IO Int
dropMatches_KarpRabin inh _ = runDropMatches "abcdefghi" inh

{-# NOINLINE replaceMatches_Single #-}
replaceMatches_Single :: Handle -> Handle -> IO Int
replaceMatches_Single inh _ = runReplaceMatches "\n" inh

{-# NOINLINE replaceMatches_Word #-}
replaceMatches_Word :: Handle -> Handle -> IO Int
replaceMatches_Word inh _ = runReplaceMatches "\r\n" inh

{-# NOINLINE replaceMatches_KarpRabin #-}
replaceMatches_KarpRabin :: Handle -> Handle -> IO Int
replaceMatches_KarpRabin inh _ = runReplaceMatches "abcdefghi" inh

{-# NOINLINE dropSuffix_Single #-}
dropSuffix_Single :: Handle -> Handle -> IO Int
dropSuffix_Single inh _ = runDropSuffix "\n" inh

{-# NOINLINE dropSuffix_Word #-}
dropSuffix_Word :: Handle -> Handle -> IO Int
dropSuffix_Word inh _ = runDropSuffix "\r\n" inh

{-# NOINLINE dropSuffix_KarpRabin #-}
dropSuffix_KarpRabin :: Handle -> Handle -> IO Int
dropSuffix_KarpRabin inh _ = runDropSuffix "abcdefghi" inh

-------------------------------------------------------------------------------
-- Main
-------------------------------------------------------------------------------

-- | See "Naming benchmarks" in docs/Developer/Benchmarks.md.
benchmarks :: BenchEnv -> [(SpaceComplexity, Benchmark)]
benchmarks env =
      [ (SpaceO_1, mkBench "dropMatches_Single (lf)" env dropMatches_Single)
      , (SpaceO_1, mkBench "dropMatches_Word (crlf)" env dropMatches_Word)
      , (SpaceO_1, mkBench "dropMatches_KarpRabin (abcdefghi)" env
            dropMatches_KarpRabin)
      , (SpaceO_1, mkBench "replaceMatches_Single (lf)" env
            replaceMatches_Single)
      , (SpaceO_1, mkBench "replaceMatches_Word (crlf)" env
            replaceMatches_Word)
      , (SpaceO_1, mkBench "replaceMatches_KarpRabin (abcdefghi)" env
            replaceMatches_KarpRabin)
      , (SpaceO_1, mkBench "dropSuffix_Single (lf)" env dropSuffix_Single)
      , (SpaceO_1, mkBench "dropSuffix_Word (crlf)" env dropSuffix_Word)
      , (SpaceO_1, mkBench "dropSuffix_KarpRabin (abcdefghi)" env
            dropSuffix_KarpRabin)
      ]
