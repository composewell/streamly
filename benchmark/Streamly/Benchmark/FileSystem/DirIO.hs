-- |
-- Module      : Streamly.Benchmark.FileSystem.DirIO
-- Copyright   : (c) 2019 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

{-# LANGUAGE CPP #-}

module Main (main) where

--------------------------------------------------------------------------------
-- Imports
--------------------------------------------------------------------------------

import Control.Monad (void)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Streamly.Benchmark.Common (o_1_space_prefix)

import qualified Streamly.Data.Stream.Prelude as Stream
import qualified Streamly.Data.Fold as Fold

import Prelude hiding (last, length)
import Test.Tasty.Bench
import BenchTestLib.DirIO

--------------------------------------------------------------------------------
-- Main
--------------------------------------------------------------------------------

moduleName :: String
moduleName = "FileSystem.DirIO"

-- | List the current directory recursively
main :: IO ()
main = do
    setLocaleEncoding utf8

    let bigTree = "benchmark-tmp/dir-structure-big"
    void $ createDirStucture bigTree 5 5 5

    -- Use nfAppIO so that the stream depends on the argument bigTree. With
    -- nfIO the stream is a closed expression, and GHC may float it to a
    -- top-level constant that does not fuse with the fold.
    defaultMain
        [ bgroup (o_1_space_prefix moduleName)
#if !defined(mingw32_HOST_OS) && !defined(__MINGW32__)
           $ bench "listDirByteChunked (big)" (nfAppIO
               (Stream.fold Fold.drain . listDirByteChunked) bigTree) :
#endif
            [ bench "listDirUnfoldDfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirUnfoldDfs id) bigTree
            , bench "listDirUnfoldBfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirUnfoldBfs id) bigTree
            , bench "listDirUnfoldWideDfsRev (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirUnfoldWideDfsRev id) bigTree
            , bench "listDirUnfoldWideDfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirUnfoldWideDfs id) bigTree
            , bench "listDirConcatDfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirConcatDfs id) bigTree
            , bench "listDirConcatBfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirConcatBfs id) bigTree
            , bench "listDirConcatWideDfsRev (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirConcatWideDfsRev id) bigTree
            , bench "listDirConcatWideDfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirConcatWideDfs id) bigTree
            , bench "listDirAppend (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirAppend id) bigTree
            , bench "listDirInterleave (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirInterleave id) bigTree
            , bench "listDirPar (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirPar id) bigTree
            , bench "listDirParInterleaved (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirParInterleaved id) bigTree
            , bench "listDirParOrdered (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirParOrdered id) bigTree
            , bench "listDirChunkDfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkDfs id) bigTree
            , bench "listDirChunkBfs (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkBfs id) bigTree
            , bench "listDirChunkWideDfsRev (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkWideDfsRev id) bigTree
            , bench "listDirChunkAppend (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkAppend id) bigTree
            , bench "listDirChunkInterleave (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkInterleave id) bigTree
            , bench "listDirChunkPar (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkPar id) bigTree
            , bench "listDirChunkParInterleaved (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkParInterleaved id)
                  bigTree
            , bench "listDirChunkParOrdered (big)" $ nfAppIO
                  (Stream.fold Fold.drain . listDirChunkParOrdered id) bigTree
            ]
        ]
