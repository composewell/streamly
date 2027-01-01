-------------------------------------------------------------------------------
-- Benchmark helpers
-------------------------------------------------------------------------------

{-# INLINE benchIO #-}
benchIO :: NFData b => String -> (Int -> IO b) -> Benchmark
benchIO name f = bench name $ nfIO $ randomRIO (1, 1 :: Int) >>= f

{-# INLINE withArray #-}
withArray :: Int -> (Arr Int -> IO b) -> Int -> IO b
withArray value f n = sourceIntFromTo value n >>= f

{-# INLINE withStream #-}
withStream :: Int -> (S.Stream IO Int -> IO b) -> Int -> IO b
withStream value f = f . P.sourceUnfoldrM value

-------------------------------------------------------------------------------
-- Bench Ops
-------------------------------------------------------------------------------

{-# INLINE sourceIntFromTo #-}
sourceIntFromTo :: Int -> Int -> IO (Arr Int)
sourceIntFromTo value n =
    S.fold (A.createOf value) $ S.enumerateFromTo n (n + value)

#if defined(ARRAY_UNBOXED)
{-# ANN createOf (PermitPatternMatches [''Int, ''IO, ''SPEC]) #-}
{-# ANN createOf (PermitConstructions [''A.Array]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN createOf (PermitPatternMatches [''Int]) #-}
{-# ANN createOf (PermitConstructions [''A.Array]) #-}
{-# ANN createOf (PermitTypeClasses [''IP]) #-}
{-# ANN createOf (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN createOf CheckFusion #-}
#endif
{-# NOINLINE createOf #-}
createOf :: Int -> Int -> IO (Arr Int)
createOf = sourceIntFromTo

#if defined(ARRAY_UNBOXED)
{-# ANN createOf_Unfoldr CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN createOf_Unfoldr (PermitTypeClasses [''IP]) #-}
{-# ANN createOf_Unfoldr (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN createOf_Unfoldr CheckFusion #-}
#endif
{-# NOINLINE createOf_Unfoldr #-}
createOf_Unfoldr :: Int -> Int -> IO (Arr Int)
createOf_Unfoldr value n =
    let step cnt =
            if cnt > n + value
            then Nothing
            else Just (cnt, cnt + 1)
    in S.fold (A.createOf value) $ S.unfoldr step n

#if defined(ARRAY_UNBOXED)
{-# ANN createOf_FromList (PermitPatternMatches [''[], ''Int]) #-}
{-# ANN createOf_FromList (PermitConstructions [''[], ''Int]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN createOf_FromList (PermitPatternMatches [''[]]) #-}
{-# ANN createOf_FromList (PermitConstructions [''[], ''Int]) #-}
{-# ANN createOf_FromList (PermitTypeClasses [''IP]) #-}
{-# ANN createOf_FromList (PermitCalls ['error]) #-}
#else
{-# ANN createOf_FromList CheckFusion #-}
#endif
{-# NOINLINE createOf_FromList #-}
createOf_FromList :: Int -> Int -> IO (Arr Int)
createOf_FromList value n =
    S.fold (A.createOf value) $ S.fromList [n..n+value]

#if defined(ARRAY_UNBOXED)
{-# ANN create CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN create (PermitTypeClasses [''IP]) #-}
{-# ANN create (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN create CheckFusion #-}
#endif
{-# NOINLINE create #-}
create :: Int -> Int -> IO (Arr Int)
create value n =
    S.fold A.create $ S.enumerateFromTo n (n + value)

{-# INLINE parseInstance #-}
parseInstance :: P.String -> Arr Int
parseInstance str =
    let r = P.reads str
    in case r of
        [(x,"")] -> x
        _ -> P.error "parseInstance: no parse"

#if defined(ARRAY_UNBOXED)
{-# ANN read_ReadInstance (PermitPatternMatches
    [''[], ''(,), ''A.Array, ''Int]) #-}
{-# ANN read_ReadInstance (PermitConstructions
    [''Int, ''[]]) #-}
{-# ANN read_ReadInstance (PermitTypeClasses [''Read, ''Unbox]) #-}
#elif defined(ARRAY_GENERIC)
-- No annotations here: the generic Read instance constructs
-- GHC.Internal.Text.ParserCombinators.ReadP.P, which base does not export
-- (Text.ParserCombinators.ReadP exports only ReadP and ReadS), so that
-- forbidden construction cannot be named in a PermitConstructions list. An
-- unannotated binding is not checked by the plugin.
#else
{-# ANN read_ReadInstance CheckFusion #-}
#endif
{-# NOINLINE read_ReadInstance #-}
read_ReadInstance :: Int -> Int -> IO (Arr Int)
read_ReadInstance value n =
    let testStr = "fromList " ++ show [n..n+value]
    in return $! parseInstance testStr


#if defined(ARRAY_UNBOXED)
{-# ANN show_ShowInstance (PermitPatternMatches [''A.Array]) #-}
{-# ANN show_ShowInstance (PermitConstructions [''[], ''Int, ''A.Array]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN show_ShowInstance (PermitPatternMatches [''A.Array]) #-}
{-# ANN show_ShowInstance (PermitConstructions [''[], ''A.Array]) #-}
{-# ANN show_ShowInstance (PermitTypeClasses [''IP]) #-}
{-# ANN show_ShowInstance (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN show_ShowInstance CheckFusion #-}
#endif
{-# NOINLINE show_ShowInstance #-}
show_ShowInstance :: Int -> Int -> IO P.String
show_ShowInstance value = withArray value (return . showInstance)

#if defined(ARRAY_UNBOXED)
{-# ANN eq_EqInstance CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN eq_EqInstance (PermitTypeClasses [''IP]) #-}
{-# ANN eq_EqInstance (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN eq_EqInstance CheckFusion #-}
#endif
{-# NOINLINE eq_EqInstance #-}
eq_EqInstance :: Int -> Int -> IO Bool
eq_EqInstance value = withArray value $ \src -> return (src == src)

#if defined(ARRAY_UNBOXED)
{-# ANN notEq_EqInstance CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN notEq_EqInstance (PermitTypeClasses [''IP]) #-}
{-# ANN notEq_EqInstance (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN notEq_EqInstance CheckFusion #-}
#endif
{-# NOINLINE notEq_EqInstance #-}
notEq_EqInstance :: Int -> Int -> IO Bool
notEq_EqInstance value = withArray value $ \src -> return (src P./= src)

#if defined(ARRAY_UNBOXED)
{-# ANN lt_OrdInstance CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN lt_OrdInstance (PermitTypeClasses [''IP]) #-}
{-# ANN lt_OrdInstance (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN lt_OrdInstance CheckFusion #-}
#endif
{-# NOINLINE lt_OrdInstance #-}
lt_OrdInstance :: Int -> Int -> IO Bool
lt_OrdInstance value = withArray value $ \src -> return (src P.< src)

#if defined(ARRAY_UNBOXED)
{-# ANN min_OrdInstance CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN min_OrdInstance (PermitPatternMatches [''Ordering]) #-}
{-# ANN min_OrdInstance (PermitTypeClasses [''IP]) #-}
{-# ANN min_OrdInstance (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN min_OrdInstance CheckFusion #-}
#endif
{-# NOINLINE min_OrdInstance #-}
min_OrdInstance :: Int -> Int -> IO (Arr Int)
min_OrdInstance value = withArray value $ \src -> return (P.min src src)

{-# INLINE showInstance #-}
showInstance :: Arr Int -> P.String
showInstance = P.show

#if defined(ARRAY_UNBOXED)
{-# ANN foldl'_Reader (PermitPatternMatches [''A.Array, ''Int, ''IO]) #-}
{-# ANN foldl'_Reader (PermitConstructions [''Int, ''A.Array]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN foldl'_Reader (PermitPatternMatches [''Int, ''A.Array]) #-}
{-# ANN foldl'_Reader (PermitConstructions [''Int, ''A.Array]) #-}
{-# ANN foldl'_Reader (PermitTypeClasses [''IP]) #-}
{-# ANN foldl'_Reader (PermitCalls ['error]) #-}
#else
{-# ANN foldl'_Reader CheckFusion #-}
#endif
{-# NOINLINE foldl'_Reader #-}
foldl'_Reader :: Int -> Int -> IO Int
foldl'_Reader value =
    withArray value $ S.fold (Fold.foldl' (+) 0) . S.unfold A.reader

-------------------------------------------------------------------------------
-- Elimination
-------------------------------------------------------------------------------

#if defined(ARRAY_UNBOXED)
{-# ANN reader (PermitPatternMatches [''A.Array, ''Int, ''IO]) #-}
{-# ANN reader (PermitConstructions [''A.Array]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN reader (PermitPatternMatches [''A.Array, ''Int]) #-}
{-# ANN reader (PermitConstructions [''A.Array]) #-}
{-# ANN reader (PermitTypeClasses [''IP]) #-}
{-# ANN reader (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN reader CheckFusion #-}
#endif
{-# NOINLINE reader #-}
reader :: Int -> Int -> IO ()
reader value = withArray value $ S.fold Fold.drain . S.unfold A.reader

#if defined(ARRAY_UNBOXED)
{-# ANN readRev CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN readRev (PermitTypeClasses [''IP]) #-}
{-# ANN readRev (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN readRev CheckFusion #-}
#endif
{-# NOINLINE readRev #-}
readRev :: Int -> Int -> IO ()
readRev value = withArray value $ S.fold Fold.drain . A.readRev

#if defined(ARRAY_UNBOXED)
{-# ANN createOf_UnfoldrM CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN createOf_UnfoldrM (PermitTypeClasses [''IP]) #-}
{-# ANN createOf_UnfoldrM (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN createOf_UnfoldrM CheckFusion #-}
#endif
{-# NOINLINE createOf_UnfoldrM #-}
createOf_UnfoldrM :: Int -> Int -> IO (Arr Int)
createOf_UnfoldrM value = withStream value (S.fold (A.createOf value))

-------------------------------------------------------------------------------
-- Bench groups
-------------------------------------------------------------------------------

typeCommonBenchmarks :: Int -> [(SpaceComplexity, Benchmark)]
typeCommonBenchmarks size =
      [ (SpaceO_1, benchIO "create (enumerateFromTo)" $ create size)
      , (SpaceO_1, benchIO "createOf (enumerateFromTo)" $ createOf size)
      , (SpaceO_1, benchIO "fromListN (enumerateFromTo)"
            $ fromListN size)
      , (SpaceO_1, benchIO "createOf_Unfoldr" $ createOf_Unfoldr size)
      , (SpaceO_1, benchIO "createOf_FromList" $ createOf_FromList size)
      , (SpaceO_1, benchIO "show_ShowInstance" $ show_ShowInstance size)
      , (SpaceO_1, benchIO "read_ReadInstance" $ read_ReadInstance size)

      , (SpaceO_1, benchIO "eq_EqInstance" $ eq_EqInstance size)
      , (SpaceO_1, benchIO "notEq_EqInstance" $ notEq_EqInstance size)
      , (SpaceO_1, benchIO "lt_OrdInstance" $ lt_OrdInstance size)
      , (SpaceO_1, benchIO "min_OrdInstance" $ min_OrdInstance size)
      , (SpaceO_1, benchIO "foldl'_Reader" $ foldl'_Reader size)
      , (SpaceO_1, benchIO "reader" $ reader size)
      , (SpaceO_1, benchIO "readRev" $ readRev size)

      , (HeapO_n, benchIO "createOf_UnfoldrM" $ createOf_UnfoldrM size)
      ]
