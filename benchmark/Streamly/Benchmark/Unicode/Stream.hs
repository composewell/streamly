
--
-- Module      : Streamly.Unicode.Stream
-- Copyright   : (c) 2019 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

#undef FUSION_CHECK
#ifdef FUSION_CHECK
{-# OPTIONS_GHC -ddump-simpl -ddump-to-file -dsuppress-all #-}
#endif

#ifdef __HADDOCK_VERSION__
#undef INSPECTION
#endif

#ifdef INSPECTION
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fplugin Test.Inspection.Plugin #-}
#endif

import Control.Monad (unless)
import Streamly.Data.Stream (Stream)
import Streamly.Data.Fold (Fold)
import Prelude hiding (last, length)
import System.Directory (doesFileExist)
import System.IO (Handle, IOMode(..), hPutStrLn, stderr, withFile)
-- import Streamly.Internal.System.IO (arrayPayloadSize)

import qualified Streamly.Data.Array as Array
import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.Data.Unfold as Unfold
import qualified Streamly.Internal.FileSystem.Handle as Handle
import qualified Streamly.Internal.Unicode.Array as UnicodeArr
import qualified Streamly.Internal.Unicode.Stream as Unicode
-- import qualified Streamly.Internal.Data.Array as Array

import Test.Tasty.Bench hiding (env)
import Streamly.Benchmark.Common
import Streamly.Benchmark.Common.Handle

#ifdef INSPECTION
import Streamly.Internal.Data.MutByteArray (Unbox)
import Streamly.Internal.Data.Stream (Step(..))
import qualified Streamly.Internal.Data.MutArray as MutArray
import qualified Streamly.Internal.Data.Fold as Fold
import qualified Streamly.Internal.Data.Producer as Producer
import qualified Streamly.Internal.Data.Tuple.Strict as Strict

import Test.Inspection
#endif

moduleName :: String
moduleName = "Unicode.Stream"

-- | Copy file
{-# NOINLINE copyCodecUtf8ArraysLenient #-}
copyCodecUtf8ArraysLenient :: Handle -> Handle -> IO ()
copyCodecUtf8ArraysLenient inh outh =
   Stream.fold (Handle.write outh)
     $ Unicode.encodeUtf8'
     $ Unicode.decodeUtf8Chunks
     $ Handle.readChunks inh

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'copyCodecUtf8ArraysLenient
-- inspect $ 'copyCodecUtf8ArraysLenient `hasNoType` ''Step
#endif

-------------------------------------------------------------------------------
-- copy with group/ungroup transformations
-------------------------------------------------------------------------------

{-# INLINE splitOnSuffix #-}
splitOnSuffix
    :: (Monad m)
    => (a -> Bool) -> Fold m a b -> Stream m a -> Stream m b
splitOnSuffix predicate f = Stream.foldMany (Fold.takeEndBy_ predicate f)

-- XXX require @-fspec-constr-recursive=12@.
{-# NOINLINE linesUnlinesCopy #-}
linesUnlinesCopy :: Handle -> Handle -> IO ()
linesUnlinesCopy inh outh =
    Stream.fold (Handle.write outh)
      $ Unicode.encodeLatin1'
      $ Unicode.unlines Unfold.fromList
      $ splitOnSuffix (== '\n') Fold.toList
      $ Unicode.decodeLatin1
      $ Stream.unfold Handle.reader inh

{-# NOINLINE linesUnlinesArrayWord8Copy #-}
linesUnlinesArrayWord8Copy :: Handle -> Handle -> IO ()
linesUnlinesArrayWord8Copy inh outh =
    Stream.fold (Handle.write outh)
      $ Stream.unfoldEachEndBy 10 Array.reader
      $ splitOnSuffix (== 10) Array.create
      $ Stream.unfold Handle.reader inh

-- XXX splitSuffixOn requires -funfolding-use-threshold=150 for better fusion
-- XXX require @-fspec-constr-recursive=12@.
-- | Lines and unlines
{-# NOINLINE linesUnlinesArrayCharCopy #-}
linesUnlinesArrayCharCopy :: Handle -> Handle -> IO ()
linesUnlinesArrayCharCopy inh outh =
    Stream.fold (Handle.write outh)
      $ Unicode.encodeLatin1'
      $ UnicodeArr.unlines
      $ UnicodeArr.lines
      $ Unicode.decodeLatin1
      $ Stream.unfold Handle.reader inh

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'linesUnlinesArrayCharCopy [''Unbox]
-- inspect $ 'linesUnlinesArrayCharCopy `hasNoType` ''Step
#endif

-- XXX to write this we need to be able to map decodeUtf8 on the Array.read fold.
-- For that we have to write decodeUtf8 as a Pipe.
{-
{-# INLINE linesUnlinesArrayUtf8Copy #-}
linesUnlinesArrayUtf8Copy :: Handle -> Handle -> IO ()
linesUnlinesArrayUtf8Copy inh outh =
    Stream.fold (Handle.write outh)
      $ Unicode.encodeLatin1'
      $ Stream.intercalate (Array.fromList [10]) (pipe Unicode.decodeUtf8P Array.read)
      $ Stream.splitOnSuffix (== '\n') (IFold.map Unicode.encodeUtf8' Array.write)
      $ Unicode.decodeLatin1
      $ Stream.unfold Handle.read inh
-}

-- | Word, unwords and copy
{-# NOINLINE wordsUnwordsCopyWord8 #-}
wordsUnwordsCopyWord8 :: Handle -> Handle -> IO ()
wordsUnwordsCopyWord8 inh outh =
    Stream.fold (Handle.write outh)
        $ Stream.unfoldEachEndBy 32 Unfold.fromList
        $ Stream.wordsBy isSp Fold.toList
        $ Stream.unfold Handle.reader inh

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'wordsUnwordsCopyWord8
-- inspect $ 'wordsUnwordsCopyWord8 `hasNoType` ''Step
#endif

-- | Word, unwords and copy
{-# NOINLINE wordsUnwordsCopy #-}
wordsUnwordsCopy :: Handle -> Handle -> IO ()
wordsUnwordsCopy inh outh =
    Stream.fold (Handle.write outh)
      $ Unicode.encodeLatin1'
      $ Unicode.unwords Unfold.fromList
      -- XXX This pipeline does not fuse with wordsBy but fuses with splitOn
      -- with -funfolding-use-threshold=300.  With wordsBy it does not fuse
      -- even with high limits for inlining and spec-constr ghc options. With
      -- -funfolding-use-threshold=400 it performs pretty well and there
      -- is no evidence in the core that a join point involving Step
      -- constructors is not getting inlined. Not being able to fuse at all in
      -- this case could be an unknown issue, need more investigation.
      $ Stream.wordsBy isSpace Fold.toList
      -- -- $ Stream.splitOn isSpace Fold.toList
      $ Unicode.decodeLatin1
      $ Stream.unfold Handle.reader inh

#ifdef INSPECTION
-- inspect $ hasNoTypeClasses 'wordsUnwordsCopy
-- inspect $ 'wordsUnwordsCopy `hasNoType` ''Step
#endif

-- XXX require @-fspec-constr-recursive=12@.
{-# NOINLINE wordsUnwordsCharArrayCopy #-}
wordsUnwordsCharArrayCopy :: Handle -> Handle -> IO ()
wordsUnwordsCharArrayCopy inh outh =
    Stream.fold (Handle.write outh)
      $ Unicode.encodeLatin1'
      $ UnicodeArr.unwords
      $ UnicodeArr.words
      $ Unicode.decodeLatin1
      $ Stream.unfold Handle.reader inh

-------------------------------------------------------------------------------
-- copy unfold
-------------------------------------------------------------------------------

-- | Copy file (encodeLatin1')
{-# NOINLINE copyStreamLatin1' #-}
copyStreamLatin1' :: Handle -> Handle -> IO ()
copyStreamLatin1' inh outh =
   Stream.fold (Handle.write outh)
     $ Unicode.encodeLatin1'
     $ Unicode.decodeLatin1
     $ Stream.unfold Handle.reader inh

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'copyStreamLatin1'
inspect $ 'copyStreamLatin1' `hasNoType` ''Step
inspect $ 'copyStreamLatin1' `hasNoType` ''Producer.ConcatState -- Handle.read/UF.many

inspect $ 'copyStreamLatin1' `hasNoType` ''Fold.Step
inspect $ 'copyStreamLatin1' `hasNoType` ''MutArray.ArrayUnsafe -- Handle.write/writeNUnsafe
                                                             -- Handle.read/Array.read
inspect $ 'copyStreamLatin1' `hasNoType` ''Strict.Tuple3' -- Handle.write/chunksOf
#endif

-- | Copy file (encodeLatin1)
{-# NOINLINE copyStreamLatin1 #-}
copyStreamLatin1 :: Handle -> Handle -> IO ()
copyStreamLatin1 inh outh =
   Stream.fold (Handle.write outh)
     $ Unicode.encodeLatin1
     $ Unicode.decodeLatin1
     $ Stream.unfold Handle.reader inh

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'copyStreamLatin1
inspect $ 'copyStreamLatin1 `hasNoType` ''Step
inspect $ 'copyStreamLatin1 `hasNoType` ''Producer.ConcatState -- Handle.read/UF.many

inspect $ 'copyStreamLatin1 `hasNoType` ''Fold.ManyState
inspect $ 'copyStreamLatin1 `hasNoType` ''Fold.Step
inspect $ 'copyStreamLatin1 `hasNoType` ''MutArray.ArrayUnsafe -- Handle.write/writeNUnsafe
                                                            -- Handle.read/Array.read
inspect $ 'copyStreamLatin1 `hasNoType` ''Strict.Tuple3' -- Handle.write/chunksOf
#endif

-- | Copy file
copyStreamUtf8' :: Handle -> Handle -> IO ()
copyStreamUtf8' inh outh =
   Stream.fold (Handle.write outh)
     $ Unicode.encodeUtf8'
     $ Unicode.decodeUtf8'
     $ Stream.unfold Handle.reader inh

{-
-- | Copy file
{-# NOINLINE copyStreamUtf16 #-}
copyStreamUtf16 :: Handle -> Handle -> IO ()
copyStreamUtf16 inh outh =
   Stream.fold (Handle.writeChunks outh)
     $ fmap Array.unsafeCast $ Array.chunksOf (arrayPayloadSize (16 * 1024))
     $ Unicode.encodeUtf16le'
     $ Unicode.decodeUtf16le
     -- XXX we have a commented implementation of mkEvenW8Chunks in
     -- streamly-core Unicode module, copy it here to enable this benchmark.
     $ Array.concat $ fmap Array.unsafeCast $ Unicode.mkEvenW8Chunks
     $ Handle.readChunks inh
 -}

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'copyStreamUtf8'
-- inspect $ '_copyStreamUtf8 `hasNoType` ''Step
-- inspect $ '_copyStreamUtf8 `hasNoType` ''Array.FlattenState
-- inspect $ '_copyStreamUtf8 `hasNoType` ''D.UnfoldEachState
#endif

-- | Copy file
{-# NOINLINE copyStreamUtf8 #-}
copyStreamUtf8 :: Handle -> Handle -> IO ()
copyStreamUtf8 inh outh =
   Stream.fold (Handle.write outh)
     $ Unicode.encodeUtf8
     $ Unicode.decodeUtf8
     $ Stream.unfold Handle.reader inh

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'copyStreamUtf8
-- inspect $ 'copyStreamUtf8Lax `hasNoType` ''Step
-- inspect $ 'copyStreamUtf8Lax `hasNoType` ''Array.FlattenState
-- inspect $ 'copyStreamUtf8Lax `hasNoType` ''D.UnfoldEachState
#endif

{-# NOINLINE copyStreamUtf8'Fold #-}
copyStreamUtf8'Fold :: Handle -> Handle -> IO ()
copyStreamUtf8'Fold inh outh =
   Stream.fold (Handle.write outh)
     $ Unicode.encodeUtf8
     $ Stream.catRights
     $ Stream.parseMany Unicode.writeCharUtf8'
     $ Stream.unfold Handle.reader inh

{-# NOINLINE copyStreamUtf8Parser #-}
copyStreamUtf8Parser :: Handle -> Handle -> IO ()
copyStreamUtf8Parser inh outh =
   Stream.fold (Handle.write outh)
     $ Unicode.encodeUtf8
     $ Stream.catRights $ Stream.parseMany
           (Unicode.parseCharUtf8With Unicode.TransliterateCodingFailure)
     $ Stream.unfold Handle.reader inh

-------------------------------------------------------------------------------
-- read and decode
-------------------------------------------------------------------------------

-- XXX investigate why we need an INLINE in this case (GHC)
{-# INLINE readDecodeLatin1 #-}
readDecodeLatin1 :: Handle -> IO ()
readDecodeLatin1 inh =
   Stream.fold Fold.drain
     $ Unicode.decodeLatin1
     $ Handle.read inh

readCountLines :: Handle -> IO Int
readCountLines =
    Stream.fold Fold.length
        . Unicode.lines Fold.drain
        . Unicode.decodeLatin1
        . Handle.read

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'readCountLines
inspect $ 'readCountLines `hasNoType` ''Step
inspect $ 'readCountLines `hasNoType` ''Producer.ConcatState -- Handle.read/UF.many
inspect $ 'readCountLines `hasNoType` ''MutArray.ArrayUnsafe  -- Handle.read/Array.read
#endif

readCountWords :: Handle -> IO Int
readCountWords =
    Stream.fold Fold.length
        . Unicode.words Fold.drain
        . Unicode.decodeLatin1
        . Handle.read

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'readCountWords
-- inspect $ 'readCountWords `hasNoType` ''Step
#endif

readDecodeUtf8 :: Handle -> IO ()
readDecodeUtf8 inh =
   Stream.fold Fold.drain
     $ Unicode.decodeUtf8
     $ Handle.read inh

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'readDecodeUtf8
-- inspect $ 'readDecodeUtf8Lax `hasNoType` ''Step
#endif

toChunksDecodeUtf8Arrays :: Handle -> IO ()
toChunksDecodeUtf8Arrays =
   Stream.drain . Unicode.decodeUtf8Chunks . Handle.readChunks

#ifdef INSPECTION
inspect $ hasNoTypeClasses 'toChunksDecodeUtf8Arrays
-- inspect $ 'toChunksDecodeUtf8Arrays `hasNoType` ''Step
#endif

-------------------------------------------------------------------------------
-- Valid UTF-8 input
-------------------------------------------------------------------------------

-- The input file of mkBench is random bytes, so most multibyte sequences in
-- it are invalid. These benchmarks use text in several scripts, with
-- characters of one to four bytes in UTF-8.
utf8Sample :: String
utf8Sample = unlines
    [ "The quick brown fox jumps over the lazy dog, 0123456789."
    , "Café, naïve, façade, Ångström, Straße, Øresund, Kraków."
    , "Ελληνικά γράμματα, русский текст, עברית, العربية."
    , "日本語の文章、中文文本、한국어 텍스트。"
    , "हिन्दी पाठ, தமிழ் உரை, ภาษาไทย."
    , "Emoji: 😀 🎉 🚀 👍 🌍."
    ]

utf8InFile :: String
utf8InFile = scratchDir ++ "in-utf8-10MB.txt"

-- The output file of mkBench is kept open for writing, so it cannot be opened
-- again.
utf8OutFile :: String
utf8OutFile = scratchDir ++ "out-utf8.txt"

createUtf8InFile :: IO ()
createUtf8InFile = do
    exists <- doesFileExist utf8InFile
    unless exists $ do
        hPutStrLn stderr $ "creating input file " ++ utf8InFile
        let sample = Stream.fromList utf8Sample :: Stream IO Char
        len <- Stream.fold Fold.length $ Unicode.encodeUtf8' sample
        withFile utf8InFile WriteMode $ \h ->
            Stream.fold (Handle.write h)
                $ Unicode.encodeUtf8'
                $ Stream.unfoldEach Unfold.fromList
                $ Stream.replicate (10 * 1024 * 1024 `div` len) utf8Sample

mkBenchUtf8 :: String -> (Handle -> Handle -> IO ()) -> Benchmark
mkBenchUtf8 name action =
    bench name $ nfIO $
        withFile utf8InFile ReadMode $ \inh ->
            withFile utf8OutFile WriteMode $ \outh -> action inh outh

allBenchmarks :: BenchEnv -> [Benchmark]
allBenchmarks env =
    [ bgroup (o_1_space_prefix moduleName)
        [ -- read with Latin1 decoding
          mkBench "Unicode.decodeLatin1 (read file)" env
            $ \inh _ -> readDecodeLatin1 inh
        , mkBench "Unicode.lines . Unicode.decodeLatin1 (wc -l)" env
            $ \inh _ -> readCountLines inh
        , mkBench "Unicode.words . Unicode.decodeLatin1 (wc -w)" env
            $ \inh _ -> readCountWords inh

        -- read with utf8 decoding
        , mkBenchSmall "Unicode.decodeUtf8" env $ \inh _ ->
            readDecodeUtf8 inh
        , mkBenchSmall "Unicode.decodeUtf8Chunks" env $ \inh _ ->
            toChunksDecodeUtf8Arrays inh

        -- XXX all these require @-fspec-constr-recursive=12@.
          -- lines/unlines
        , mkBenchSmall "Unicode.unlines . Stream.splitOnSuffix ([Word8])" env
            $ \inh outh -> linesUnlinesCopy inh outh
        , mkBenchSmall "Stream.unfoldEachEndBy . Stream.splitOnSuffix (Array Word8)" env
            $ \inh outh -> linesUnlinesArrayWord8Copy inh outh
        , mkBenchSmall "UnicodeArray.unlines . UnicodeArray.lines (Array Char)" env
            $ \inh outh -> linesUnlinesArrayCharCopy inh outh

          -- words/unwords
        , mkBenchSmall "Stream.unfoldEachEndBy . Stream.wordsBy ([Word8])" env
            $ \inh outh -> wordsUnwordsCopyWord8 inh outh
        , mkBenchSmall "Unicode.unwords . Stream.wordsBy ([Char])" env
            $ \inh outh -> wordsUnwordsCopy inh outh
        , mkBenchSmall "UnicodeArray.unwords . UnicodeArray.words (Array Char)" env
            $ \inh outh -> wordsUnwordsCharArrayCopy inh outh

        -- decode/encode
        , mkBenchSmall "Unicode.decodeUtf8Chunks . Unicode.encodeUtf8' (copy)" env $ \inH outH ->
            copyCodecUtf8ArraysLenient inH outH

        -- XXX all these require @-fspec-constr-recursive=12@.
        -- This needs an ascii file, as decode just errors out.
        , mkBench "Unicode.encodeLatin1' . Unicode.decodeLatin1 (copy)" env $ \inh outh ->
            copyStreamLatin1' inh outh
        , mkBench "Unicode.encodeLatin1 . Unicode.decodeLatin1 (copy)" env $ \inh outh ->
            copyStreamLatin1 inh outh
        , mkBenchSmall "Unicode.encodeUtf8 . Unicode.decodeUtf8 (copy)" env $ \inh outh ->
            copyStreamUtf8 inh outh

        -- valid UTF-8 input
        , mkBenchUtf8
            "Unicode.encodeUtf8' . Unicode.decodeUtf8' (copy, valid UTF-8)"
            copyStreamUtf8'
        , mkBenchUtf8
            "Unicode.encodeUtf8 . Unicode.decodeUtf8 (copy, valid UTF-8)"
            copyStreamUtf8
        , mkBenchUtf8
            ("Unicode.encodeUtf8 . Stream.parseMany Unicode.writeCharUtf8'"
                ++ " (copy, valid UTF-8)")
            copyStreamUtf8'Fold
        , mkBenchUtf8
            ("Unicode.encodeUtf8 . Stream.parseMany Unicode.parseCharUtf8"
                ++ " (copy, valid UTF-8)")
            copyStreamUtf8Parser
        {-
        , mkBenchSmall "Unicode.encodeUtf16le' . Unicode.decodeUtf16le (copy)" env $ \inh outh ->
            copyStreamUtf16 inh outh
        -}
        ]
    ]

main :: IO ()
main = do
#ifndef FUSION_CHECK
    env <- mkHandleBenchEnv
    createUtf8InFile
    defaultMain (allBenchmarks env)
#else
    -- Enable FUSION_CHECK macro at the beginning of the file
    -- Enable one benchmark below, and run the benchmark
    -- Check the .dump-simpl output
    env <- mkHandleBenchEnv
    let mkHandles (RefHandles {bigInH = inh, outputH = outh}) = Handles inh outh
    (Handles inh outh) <- getHandles env mkHandles
    copyStreamLatin1' inh outh
    return ()
#endif
