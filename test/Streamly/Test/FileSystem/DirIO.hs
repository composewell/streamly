-- |
-- Module      : Streamly.Test.FileSystem.DirIO
-- Copyright   : (c) 2019 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

{-# LANGUAGE CPP #-}

{-# OPTIONS_GHC -Wno-unrecognised-warning-flags #-}
{-# OPTIONS_GHC -Wno-x-partial #-}

module Main (main) where

--------------------------------------------------------------------------------
-- Imports
--------------------------------------------------------------------------------

import Data.List (sort)
import Data.Word (Word8)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Streamly.Data.Array (Array)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import qualified Streamly.Unicode.Stream as Unicode
import qualified Streamly.Internal.Unicode.Stream as Unicode (lines)
import qualified Streamly.Data.Stream as Stream
import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Data.StreamK as StreamK

#if !defined(mingw32_HOST_OS) && !defined(__MINGW32__)
import System.Directory (createDirectoryLink)
import qualified Streamly.FileSystem.DirIO as Dir
#endif

import Prelude hiding (last, length)
import BenchTestLib.DirIO

import Test.Hspec as H

--------------------------------------------------------------------------------
-- Main
--------------------------------------------------------------------------------

moduleName :: String
moduleName = "FileSystem.DirIO"

testCorrectness
    :: [FilePath] -> Stream.Stream IO Word8 -> Expectation
testCorrectness expectation lister = do
    reality <-
        Stream.fold Fold.toList
            $ StreamK.toStream
            $ StreamK.sortBy compare
            $ StreamK.fromStream
            $ Unicode.lines Fold.toList
            $ Unicode.decodeUtf8 lister
    reality `shouldBe` expectation

testCorrectnessByteChunked
    :: [FilePath] -> Stream.Stream IO (Array Word8) -> Expectation
testCorrectnessByteChunked expectation lister = do
    reality <-
         Stream.fold Fold.toList
             $ StreamK.toStream
             $ StreamK.sortBy compare
             $ StreamK.fromStream
             $ Unicode.lines Fold.toList
             $ Unicode.decodeUtf8Chunks lister
    reality `shouldBe` expectation

#if !defined(mingw32_HOST_OS) && !defined(__MINGW32__)
testSymLinkFollow :: FilePath -> Spec
testSymLinkFollow tmpDir = do
    let fp = tmpDir </> "dir-structure-small-sym"
    -- We create and use a different directory tree here for these tests because
    -- of convinence.
    pathsUnsorted <- runIO $ createDirStucture fp 2 3 0
    paths <-
        runIO
            $ Stream.fold Fold.toList
            $ StreamK.toStream
            $ StreamK.sortBy compare
            $ StreamK.fromStream $ Stream.fromList pathsUnsorted
    runIO $ do
        createDirectoryLink "./dir_1" (fp ++ "/sym-link-1")
        createDirectoryLink "./dir_1/dir_2" (fp ++ "/sym-link-2")
        createDirectoryLink "./broken_link" (fp ++ "/sym-link-3")
    let answerFollowSym =
            (fp ++ "/sym-link-1")
                : (fp ++ "/sym-link-1/dir_1")
                : (fp ++ "/sym-link-1/dir_2")
                : (fp ++ "/sym-link-1/dir_3")
                : (fp ++ "/sym-link-2")
                : paths
        answerNoFollowSym =
            (fp ++ "/sym-link-1")
                : (fp ++ "/sym-link-2")
                : (fp ++ "/sym-link-3")
                : paths
    sortedAnswerFollowSym <-
        Stream.fold Fold.toList
            $ StreamK.toStream
            $ StreamK.sortBy compare
            $ StreamK.fromStream $ Stream.fromList answerFollowSym
    sortedAnswerNoFollowSym <-
        Stream.fold Fold.toList
            $ StreamK.toStream
            $ StreamK.sortBy compare
            $ StreamK.fromStream $ Stream.fromList answerNoFollowSym
    describe "Symlink" $ do
        it "followSymlinks True" $
            testCorrectness
                sortedAnswerFollowSym
                (listDirUnfoldDfs
                     ( Dir.followSymlinks True
                     . Dir.ignoreMissing True
                     . Dir.ignoreInaccessible False
                     . Dir.ignoreSymlinkLoops False
                     )
                     fp)
        it "followSymlinks False" $
            testCorrectness
                sortedAnswerNoFollowSym
                (listDirUnfoldDfs
                     ( Dir.followSymlinks False
                     . Dir.ignoreMissing True
                     . Dir.ignoreInaccessible False
                     . Dir.ignoreSymlinkLoops False
                     )
                     fp)
#endif

-- | Only "." and ".." are to be skipped, not the other directories whose names
-- start with a dot. There is one test for each implementation of the directory
-- reading loop.
testDotDirs :: FilePath -> Spec
testDotDirs tmpDir = do
    let root = tmpDir </> "dir-structure-dot"
        create name = createDirStucture (root </> name) 1 1 1
    pathsUnsorted <- runIO $ concat <$> mapM create [".a", "..b", ".git"]
    let paths = sort pathsUnsorted
    describe "Directory names starting with a dot" $ do
        it "readEitherPaths" $
            testCorrectness (root : paths) (listDirUnfoldDfs id root)
        it "readEitherChunks" $
            testCorrectness (root : paths) (listDirChunkDfs id root)
        it "readEitherFold" $
            testCorrectness paths (listDirChunkFoldDfs id root)
        it "readEitherByteChunks" $
            testCorrectnessByteChunked paths (listDirByteChunked root)

-- XXX The concurrent listDir*Par* tests are disabled on the JS backend. They
-- crash the JS runtime intermittently with errors like
-- "h$ap_1_1_fast: unexpected closure type: 2" or "TypeError: Cannot read
-- properties of undefined (reading 't')". Enable them when the crash is fixed.
#ifndef USE_STREAMLY_CORE
skipOnJS :: Expectation -> Expectation
#ifdef javascript_HOST_ARCH
skipOnJS _ = pendingWith "crashes the JS runtime"
#else
skipOnJS = id
#endif
#endif

-- | List the current directory recursively
runTests :: FilePath -> IO ()
runTests tmpDir = do

    let smallTree = tmpDir </> "dir-structure-small"
        bigTree = tmpDir </> "dir-structure-big"
    pathsSmallUnsorted <- createDirStucture smallTree 2 3 2
    pathsBigUnsorted <- createDirStucture bigTree 5 5 5

    pathsSmall <-
        Stream.fold Fold.toList
            $ StreamK.toStream
            $ StreamK.sortBy compare
            $ StreamK.fromStream $ Stream.fromList pathsSmallUnsorted
    pathsBig <-
        Stream.fold Fold.toList
            $ StreamK.toStream
            $ StreamK.sortBy compare
            $ StreamK.fromStream $ Stream.fromList pathsBigUnsorted

    hspec $
      describe moduleName $ do
        describe "Sanity" $ do
            it "listDirByteChunked" $
                testCorrectnessByteChunked
                    (tail pathsBig) (listDirByteChunked bigTree)
            it "listDirByteChunkedFold" $
                testCorrectnessByteChunked
                    (tail pathsBig) (listDirByteChunkedFold bigTree)
            -- NOTE: The BFS traversal fails with:
            -- openDirStream: resource exhausted (Too many open files)
            -- if a bigger directory tree is used
            it "listDirUnfoldDfs" $
               testCorrectness pathsBig (listDirUnfoldDfs id bigTree)
            it "listDirUnfoldBfs" $
               testCorrectness pathsBig (listDirUnfoldBfs id bigTree)
            it "listDirUnfoldWideDfsRev" $
               testCorrectness pathsBig (listDirUnfoldWideDfsRev id bigTree)
            it "listDirUnfoldWideDfs" $
               testCorrectness pathsBig (listDirUnfoldWideDfs id bigTree)
            it "listDirConcatDfs" $
               testCorrectness pathsBig (listDirConcatDfs id bigTree)
            it "listDirConcatBfs" $
               testCorrectness pathsSmall (listDirConcatBfs id smallTree)
            it "listDirConcatWideDfsRev" $
               testCorrectness pathsSmall (listDirConcatWideDfsRev id smallTree)
            it "listDirConcatWideDfs" $
               testCorrectness pathsBig (listDirConcatWideDfs id bigTree)
            it "listDirAppend" $
               testCorrectness pathsBig (listDirAppend id bigTree)
            it "listDirInterleave" $
               testCorrectness pathsBig (listDirInterleave id bigTree)
#ifndef USE_STREAMLY_CORE
            it "listDirPar" $ skipOnJS $
               testCorrectness pathsBig (listDirPar id bigTree)
            it "listDirParInterleaved" $ skipOnJS $
               testCorrectness pathsBig (listDirParInterleaved id bigTree)
            it "listDirParOrdered" $ skipOnJS $
               testCorrectness pathsBig (listDirParOrdered id bigTree)
#endif
            it "listDirChunkDfs" $
               testCorrectness pathsBig (listDirChunkDfs id bigTree)
            it "listDirChunkBfs" $
               testCorrectness pathsSmall (listDirChunkBfs id smallTree)
            it "listDirChunkWideDfsRev" $
               testCorrectness pathsSmall (listDirChunkWideDfsRev id smallTree)
            it "listDirChunkAppend" $
               testCorrectness pathsBig (listDirChunkAppend id bigTree)
            it "listDirChunkInterleave" $
               testCorrectness pathsBig (listDirChunkInterleave id bigTree)
#ifndef USE_STREAMLY_CORE
            it "listDirChunkPar" $ skipOnJS $
               testCorrectness pathsBig (listDirChunkPar id bigTree)
            it "listDirChunkParInterleaved" $ skipOnJS $
               testCorrectness pathsBig (listDirChunkParInterleaved id bigTree)
            it "listDirChunkParOrdered" $ skipOnJS $
               testCorrectness pathsBig (listDirChunkParOrdered id bigTree)
#endif
            it "listDirChunkFoldDfs" $
               testCorrectness (tail pathsBig) (listDirChunkFoldDfs id bigTree)
            it "listDirChunkFoldBfs" $
               testCorrectness (tail pathsSmall) (listDirChunkFoldBfs id smallTree)
            it "listDirChunkFoldWideDfsRev" $
               testCorrectness
                   (tail pathsSmall) (listDirChunkFoldWideDfsRev id smallTree)
            it "listDirChunkFoldAppend" $
               testCorrectness (tail pathsBig) (listDirChunkFoldAppend id bigTree)
            it "listDirChunkFoldInterleave" $
               testCorrectness (tail pathsBig) (listDirChunkFoldInterleave id bigTree)
#ifndef USE_STREAMLY_CORE
            it "listDirChunkFoldPar" $ skipOnJS $
               testCorrectness (tail pathsBig) (listDirChunkFoldPar id bigTree)
            it "listDirChunkFoldParInterleaved" $ skipOnJS $
               testCorrectness
                   (tail pathsBig) (listDirChunkFoldParInterleaved id bigTree)
            it "listDirChunkFoldParOrdered" $ skipOnJS $
               testCorrectness (tail pathsBig) (listDirChunkFoldParOrdered id bigTree)
#endif
        testDotDirs tmpDir
#if !defined(mingw32_HOST_OS) && !defined(__MINGW32__)
        testSymLinkFollow tmpDir
#endif

-- | List the current directory recursively
main :: IO ()
main = do
    setLocaleEncoding utf8
    withSystemTempDirectory "hspec-test" runTests
