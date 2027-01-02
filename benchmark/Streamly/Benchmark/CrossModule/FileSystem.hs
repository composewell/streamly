--
-- Module      : CrossModule.FileSystem
-- Copyright   : (c) 2019 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
-- Benchmarks that combine operations from multiple library modules, primarily
-- to test fusion and performance across module boundaries (e.g. file I/O
-- fused with stream folds and chunking operations).

{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

#ifdef __HADDOCK_VERSION__
#undef INSPECTION
#endif

#ifdef INSPECTION
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fplugin Test.Inspection.Plugin #-}
#endif

#ifdef INSPECTION
-- With GHC 9.14, an unexported binding can disappear from the core, and
-- then its inspect test cannot find it. So export every binding.
module CrossModule.FileSystem where
#else
module CrossModule.FileSystem (benchmarks) where
#endif

import Data.Functor.Identity (runIdentity)
import Data.Word (Word8)
import GHC.Exts (lazy)
import GHC.Magic (inline)
import GHC.Magic (noinline)
import Streamly.Internal.Data.Array (Array)
import Streamly.Internal.Data.MutArray (ArrayUnsafe, MutArray)
import System.IO (Handle, hGetBufSome, hPutBuf)

import qualified Streamly.Data.Fold as Fold
import qualified Streamly.FileSystem.Handle as FH
import qualified Streamly.Internal.Data.Array as A
import qualified Streamly.Internal.Data.Fold as FL
import qualified Streamly.Internal.Data.Parser as PR
import qualified Streamly.Internal.Data.Stream as IP
import qualified Streamly.Data.Stream as S

import Fusion.Plugin.Types
import Streamly.Internal.Data.Fold (Tuple'Fused)
import Test.Tasty.Bench hiding (env)
import Prelude hiding (last, length)
import Streamly.Benchmark.Common
import Streamly.Benchmark.Common.Handle

#ifdef INSPECTION
import GHC.Classes (IP)
import Streamly.Internal.Data.MutByteArray (Unbox)
import Streamly.Internal.Data.Stream (Step(..), FoldMany)

import qualified Streamly.Internal.Data.Producer as Producer

import Test.Inspection
#endif

-------------------------------------------------------------------------------
-- Handle read
-------------------------------------------------------------------------------

-- | Get the last byte from a file bytestream.
{-# ANN readLast (PermitPatternMatches
    [''Int,''Array]) #-}
{-# ANN readLast (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE readLast #-}
readLast :: Handle -> IO (Maybe Word8)
readLast = S.fold Fold.latest . S.unfold FH.reader

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'readLast [''IP]
inspect $ 'readLast `hasNoType` ''Step -- S.unfold
inspect $ 'readLast `hasNoType` ''Producer.ConcatState -- FH.read/UF.many
inspect $ 'readLast `hasNoType` ''ArrayUnsafe  -- FH.read/A.read
#endif

-- | Count the number of bytes in a file.
{-# ANN readCountBytes (PermitPatternMatches
    [''Int,''Array]) #-}
{-# ANN readCountBytes (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE readCountBytes #-}
readCountBytes :: Handle -> IO Int
readCountBytes = S.fold Fold.length . S.unfold FH.reader

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'readCountBytes [''IP]
inspect $ 'readCountBytes `hasNoType` ''Step -- S.unfold
inspect $ 'readCountBytes `hasNoType` ''Producer.ConcatState -- FH.read/UF.many
inspect $ 'readCountBytes `hasNoType` ''ArrayUnsafe  -- FH.read/A.read
#endif

-- | Sum the bytes in a file.
{-# ANN readSumBytes (PermitPatternMatches
    [''Int,''Array]) #-}
{-# ANN readSumBytes (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE readSumBytes #-}
readSumBytes :: Handle -> IO Word8
readSumBytes = S.fold Fold.sum . S.unfold FH.reader

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'readSumBytes [''IP]
inspect $ 'readSumBytes `hasNoType` ''Step
inspect $ 'readSumBytes `hasNoType` ''Producer.ConcatState -- FH.read/UF.many
inspect $ 'readSumBytes `hasNoType` ''ArrayUnsafe  -- FH.read/A.read
#endif

-------------------------------------------------------------------------------
-- reduce after grouping in chunks
-------------------------------------------------------------------------------

{-# ANN chunksOfSum (PermitPatternMatches
    [''Int,''Array]) #-}
{-# ANN chunksOfSum (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE chunksOfSum #-}
chunksOfSum :: Int -> Handle -> IO Int
chunksOfSum n inh =
    S.fold Fold.length $ IP.groupsOf n FL.sum (S.unfold FH.reader inh)

-- NOTE: these three rely on the caller applying 'inline'/'noinline' (GHC.Magic)
-- at each call site to get either a fully inlined or a real out-of-line call
-- from the same definition, so they are intentionally left without a NOINLINE
-- pragma/ANN -- adding NOINLINE here would remove the unfolding that 'inline'
-- needs and defeat the small-n variant.
foldMany1ChunksOfSum :: Int -> Handle -> IO Int
foldMany1ChunksOfSum n inh =
    S.fold Fold.length
        $ IP.foldManyPost (FL.take n FL.sum) (S.unfold FH.reader inh)

foldManyChunksOfSum :: Int -> Handle -> IO Int
foldManyChunksOfSum n inh =
    S.fold Fold.length
        $ IP.foldMany (FL.take n FL.sum) (S.unfold FH.reader inh)

parseManyChunksOfSum :: Int -> Handle -> IO Int
parseManyChunksOfSum n inh =
    S.fold Fold.length
        $ IP.parseMany (PR.fromFold $ FL.take n FL.sum) (S.unfold FH.reader inh)

-- XXX investigate why we need an INLINE in this case (GHC)
-- Even though allocations remain the same in both cases inlining improves time
-- by 4x.
-- | Slice in chunks of size n and get the count of chunks.
{-# INLINE groupsOf #-}
groupsOf :: Int -> Handle -> IO Int
groupsOf n inh =
    -- writeNUnsafe gives 2.5x boost here over writeN.
    S.fold Fold.length
        $ IP.groupsOf n (A.unsafeCreateOf n) (S.unfold FH.reader inh)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'groupsOf [''IP]
inspect $ 'groupsOf `hasNoType` ''Step
inspect $ 'groupsOf `hasNoType` ''FoldMany
inspect $ 'groupsOf `hasNoType` ''ArrayUnsafe -- AT.writeNUnsafe
                                                 -- FH.read/A.read
inspect $ 'groupsOf `hasNoType` ''Producer.ConcatState -- FH.read/UF.many
#endif

{-# INLINE chunksOf #-}
chunksOf :: Int -> Handle -> IO Int
chunksOf n inh =
    S.fold Fold.length $ A.chunksOf n (S.unfold FH.reader inh)

-------------------------------------------------------------------------------
-- read chunked using toChunks
-------------------------------------------------------------------------------

-- | Get the last byte from a file bytestream.
{-# ANN toChunksLast (PermitPatternMatches
    [''Int,''Array]) #-}
{-# ANN toChunksLast (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE toChunksLast #-}
toChunksLast :: Handle -> IO (Maybe Word8)
toChunksLast inh = do
    let s = FH.readChunks inh
    larr <- IP.last s
    return $ case larr of
        Nothing -> Nothing
        Just arr -> A.getIndex (A.length arr - 1) arr

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'toChunksLast [''IP]
inspect $ 'toChunksLast `hasNoType` ''Step
#endif

-- | Count the number of bytes in a file.
{-# ANN toChunksSumLengths (PermitPatternMatches
    [''Int,''Array]) #-}
{-# ANN toChunksSumLengths (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE toChunksSumLengths #-}
toChunksSumLengths :: Handle -> IO Int
toChunksSumLengths inh =
    let s = FH.readChunks inh
    in IP.fold Fold.sum (IP.map A.length s)

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'toChunksSumLengths [''IP]
inspect $ 'toChunksSumLengths `hasNoType` ''Step
#endif

-- | Sum the bytes in a file.
{-# ANN toChunksCountBytes (PermitPatternMatches
    [''Int,''Array]) #-}
{-# ANN toChunksCountBytes (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE toChunksCountBytes #-}
toChunksCountBytes :: Handle -> IO Word8
toChunksCountBytes inh = do
    let foldlArr' f z = runIdentity . IP.foldl' f z . A.read
    let s = FH.readChunks inh
    IP.foldl' (\acc arr -> acc + foldlArr' (+) 0 arr) 0 s

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'toChunksCountBytes [''IP]
inspect $ 'toChunksCountBytes `hasNoType` ''Step
#endif

-------------------------------------------------------------------------------
-- Splitting
-------------------------------------------------------------------------------

-- | Count the number of lines in a file.
{-# ANN toChunksSplitOnSuffix (PermitPatternMatches
    [''Int,''MutArray,''Array]) #-}
{-# ANN toChunksSplitOnSuffix (PermitConstructions [''MutArray]) #-}
{-# ANN toChunksSplitOnSuffix (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE toChunksSplitOnSuffix #-}
toChunksSplitOnSuffix :: Handle -> IO Int
toChunksSplitOnSuffix =
    IP.fold Fold.length
        . A.compactEndByByte_ 10
        . FH.readChunks

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'toChunksSplitOnSuffix [''IP]
inspect $ 'toChunksSplitOnSuffix `hasNoType` ''Step
#endif

-- | Count the number of words in a file.
{-# ANN toChunksSplitOn (PermitPatternMatches
    [''Int,''MutArray,''Array]) #-}
{-# ANN toChunksSplitOn (PermitConstructions [''MutArray]) #-}
{-# ANN toChunksSplitOn (PermitCalls ['lazy, 'hGetBufSome]) #-}
{-# NOINLINE toChunksSplitOn #-}
toChunksSplitOn :: Handle -> IO Int
toChunksSplitOn =
    IP.fold Fold.length
        . A.compactSepByByte_ 32
        . FH.readChunks

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'toChunksSplitOn [''IP]
inspect $ 'toChunksSplitOn `hasNoType` ''Step
#endif

-------------------------------------------------------------------------------
-- copy with group/ungroup transformations
-------------------------------------------------------------------------------

-- | Lines and unlines
{-# ANN copyChunksSplitInterposeSuffix (PermitPatternMatches
    [''Int,''Array,''MutArray,''(),''Tuple'Fused]) #-}
{-# ANN copyChunksSplitInterposeSuffix (PermitConstructions
    [ ''Int, ''MutArray, ''Tuple'Fused, ''ArrayUnsafe]) #-}
{-# ANN copyChunksSplitInterposeSuffix (PermitCalls
    ['lazy, 'hGetBufSome, 'hPutBuf]) #-}
{-# NOINLINE copyChunksSplitInterposeSuffix #-}
copyChunksSplitInterposeSuffix :: Handle -> Handle -> IO ()
copyChunksSplitInterposeSuffix inh outh =
    IP.fold (FH.write outh)
        $ A.concatEndBy 10 . A.compactEndByByte_ 10
        $ FH.readChunks inh

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'copyChunksSplitInterposeSuffix
    [''Unbox, ''IP]
inspect $ 'copyChunksSplitInterposeSuffix `hasNoType` ''Step
#endif

-- | Words and unwords
{-# ANN copyChunksSplitInterpose (PermitPatternMatches
    [''Int,''MutArray,''Array,''(,),''Maybe,''()
    ,''Tuple'Fused]) #-}
{-# ANN copyChunksSplitInterpose (PermitConstructions
    [ ''Int, ''(,), ''MutArray, ''Maybe, ''Tuple'Fused, ''ArrayUnsafe]) #-}
{-# ANN copyChunksSplitInterpose (PermitCalls
    ['lazy, 'hGetBufSome, 'hPutBuf]) #-}
{-# NOINLINE copyChunksSplitInterpose #-}
copyChunksSplitInterpose :: Handle -> Handle -> IO ()
copyChunksSplitInterpose inh outh =
    IP.fold (FH.write outh)
        -- XXX requires @-fspec-constr-recursive=12@.
        -- XXX this is not correct word splitting combinator
        $ A.concatSepBy 32 . A.compactSepByByte_ 32
        $ FH.readChunks inh

#ifdef INSPECTION
inspect $ hasNoTypeClassesExcept 'copyChunksSplitInterpose [''Unbox, ''IP]
inspect $ 'copyChunksSplitInterpose `hasNoType` ''Step
#endif

benchmarks :: BenchEnv -> [(SpaceComplexity, Benchmark)]
benchmarks env =
    map (\b -> (SpaceO_1, b))
        [ mkBench "Fold.latest" env $ \inh _ ->
            readLast inh
        , mkBench "Fold.sum" env $ \inh _ ->
            readSumBytes inh
        , mkBench "Fold.length (wc -c)" env $ \inh _ ->
            readCountBytes inh

        -- XXX all these require @-fspec-constr-recursive=12@.
        , mkBench ("Stream.groupsOf " ++ show (bigSize env) ++ " . Fold.sum") env $
            \inh _ ->
                chunksOfSum (bigSize env) inh
        , mkBench "Stream.groupsOf 1 . Fold.sum" env $ \inh _ ->
            chunksOfSum 1 inh

        -- XXX investigate why we need inline/noinline in these cases (GHC)
        , mkBench
            ("Stream.foldManyPost " ++ show (bigSize env) ++ " . Fold.sum")
            env
            $ \inh _ -> noinline foldMany1ChunksOfSum (bigSize env) inh
        , mkBench
            "Stream.foldManyPost 1 . Fold.sum"
            env
            $ \inh _ -> inline foldMany1ChunksOfSum 1 inh
        , mkBench
            ("Stream.foldMany " ++ show (bigSize env) ++ " . Fold.sum")
            env
            $ \inh _ -> noinline foldManyChunksOfSum (bigSize env) inh
        , mkBench
            "Stream.foldMany 1 . Fold.sum"
            env
            $ \inh _ -> inline foldManyChunksOfSum 1 inh

        -- parseMany with file IO
        , mkBench
            ("Stream.parseMany (Fold.take " ++ show (bigSize env) ++ " Fold.sum)")
            env
            $ \inh _ -> noinline parseManyChunksOfSum (bigSize env) inh
        , mkBench
            "Stream.parseMany (Fold.take 1 Fold.sum)"
            env
            $ \inh _ -> inline parseManyChunksOfSum 1 inh

        -- folding chunks to arrays
        , mkBenchSmall "Stream.groupsOf 1 . Array.unsafeCreateOf" env $ \inh _ ->
            groupsOf 1 inh
        , mkBench "Stream.groupsOf 10 . Array.unsafeCreateOf" env $ \inh _ ->
            groupsOf 10 inh
        , mkBench "Stream.groupsOf 1000 . Array.unsafeCreateOf" env $ \inh _ ->
            groupsOf 1000 inh

        -- chunksOf may use a different impl than groupsOf
        , mkBenchSmall "Array.chunksOf 1" env $ \inh _ ->
            chunksOf 1 inh
        , mkBench "Array.chunksOf 10" env $ \inh _ ->
            chunksOf 10 inh
        , mkBench "Array.chunksOf 1000" env $ \inh _ ->
            chunksOf 1000 inh

        -- read chunked using toChunks
        , mkBench "Stream.last" env $ \inh _ ->
            toChunksLast inh
        -- Note: this cannot be fairly compared with GNU wc -c or wc -m as
        -- wc uses lseek to just determine the file size rather than reading
        -- and counting characters.
        , mkBench "Stream.sum . Stream.map Array.length" env $ \inh _ ->
            toChunksSumLengths inh
        , mkBench "splitOnSuffix" env $ \inh _ ->
            toChunksSplitOnSuffix inh
        , mkBench "splitOn" env $ \inh _ ->
            toChunksSplitOn inh
        , mkBench "countBytes" env $ \inh _ ->
            toChunksCountBytes inh

        -- copy with group/ungroup transformations
        , mkBench "interposeSuffix . splitOnSuffix" env $ \inh outh ->
            copyChunksSplitInterposeSuffix inh outh
        , mkBenchSmall "interpose . splitOn" env $ \inh outh ->
            copyChunksSplitInterpose inh outh
        ]
