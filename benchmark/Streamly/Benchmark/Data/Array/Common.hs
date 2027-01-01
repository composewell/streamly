-------------------------------------------------------------------------------
-- Transformation
-------------------------------------------------------------------------------

{-# INLINE composeN #-}
composeN :: P.Monad m
    => Int -> (Arr Int -> m (Arr Int)) -> Arr Int -> m (Arr Int)
composeN n f x =
    case n of
        1 -> f x
        2 -> f x P.>>= f
        3 -> f x P.>>= f P.>>= f
        4 -> f x P.>>= f P.>>= f P.>>= f
        _ -> undefined

{-# INLINE onArray #-}
onArray
    :: MonadIO m => Int -> (Stream.Stream m Int -> Stream.Stream m Int)
    -> Arr Int
    -> m (Arr Int)
onArray value f arr = S.fold (A.createOf value) $ f $ S.unfold A.reader arr

#if defined(ARRAY_UNBOXED)
{-# ANN scanl'_x1 CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN scanl'_x1 (PermitTypeClasses [''IP]) #-}
{-# ANN scanl'_x1 (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN scanl'_x1 CheckFusion #-}
#endif
{-# NOINLINE scanl'_x1 #-}
scanl'_x1 :: Int -> Int -> IO (Arr Int)
scanl'_x1 value =
    withArray value
        $ composeN 1 $ onArray value $ S.scanl (Scanl.scanl' (+) 0)

#if defined(ARRAY_UNBOXED)
{-# ANN scanl'_x4 (PermitPatternMatches
    [ ''IO, ''A.Array
    ]) #-}
{-# ANN scanl'_x4 (PermitConstructions
    [ ''A.Array
    ]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN scanl'_x4 (PermitPatternMatches [''A.Array]) #-}
{-# ANN scanl'_x4 (PermitConstructions [''A.Array]) #-}
{-# ANN scanl'_x4 (PermitTypeClasses [''IP]) #-}
{-# ANN scanl'_x4 (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN scanl'_x4 CheckFusion #-}
#endif
{-# NOINLINE scanl'_x4 #-}
scanl'_x4 :: Int -> Int -> IO (Arr Int)
scanl'_x4 value =
    withArray value
        $ composeN 4 $ onArray value $ S.scanl (Scanl.scanl' (+) 0)

#if defined(ARRAY_UNBOXED)
{-# ANN scanl1'_x1 CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN scanl1'_x1 (PermitTypeClasses [''IP]) #-}
{-# ANN scanl1'_x1 (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN scanl1'_x1 CheckFusion #-}
#endif
{-# NOINLINE scanl1'_x1 #-}
scanl1'_x1 :: Int -> Int -> IO (Arr Int)
scanl1'_x1 value =
    withArray value $ composeN 1 $ onArray value $ Stream.scanl1' (+)

#if defined(ARRAY_UNBOXED)
{-# ANN scanl1'_x4 (PermitPatternMatches
    [ ''IO, ''A.Array, ''ArrayUnsafe
    ]) #-}
{-# ANN scanl1'_x4 (PermitConstructions
    [ ''A.Array, ''ArrayUnsafe
    ]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN scanl1'_x4 (PermitPatternMatches [''A.Array]) #-}
{-# ANN scanl1'_x4 (PermitConstructions [''A.Array]) #-}
{-# ANN scanl1'_x4 (PermitTypeClasses [''IP]) #-}
{-# ANN scanl1'_x4 (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN scanl1'_x4 CheckFusion #-}
#endif
{-# NOINLINE scanl1'_x4 #-}
scanl1'_x4 :: Int -> Int -> IO (Arr Int)
scanl1'_x4 value =
    withArray value $ composeN 4 $ onArray value $ Stream.scanl1' (+)

#if defined(ARRAY_UNBOXED)
{-# ANN fmap_x1 CheckFusion #-}
#elif defined(ARRAY_GENERIC)
{-# ANN fmap_x1 (PermitTypeClasses [''IP]) #-}
{-# ANN fmap_x1 (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN fmap_x1 CheckFusion #-}
#endif
{-# NOINLINE fmap_x1 #-}
fmap_x1 :: Int -> Int -> IO (Arr Int)
fmap_x1 value = withArray value $ composeN 1 $ onArray value $ fmap (+1)

#if defined(ARRAY_UNBOXED)
{-# ANN fmap_x4 (PermitPatternMatches
    [ ''IO, ''A.Array, ''ArrayUnsafe
    ]) #-}
{-# ANN fmap_x4 (PermitConstructions
    [ ''A.Array, ''ArrayUnsafe
    ]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN fmap_x4 (PermitPatternMatches [''A.Array]) #-}
{-# ANN fmap_x4 (PermitConstructions [''A.Array]) #-}
{-# ANN fmap_x4 (PermitTypeClasses [''IP]) #-}
{-# ANN fmap_x4 (PermitCalls ['readArray#, 'writeArray#, 'error]) #-}
#else
{-# ANN fmap_x4 CheckFusion #-}
#endif
{-# NOINLINE fmap_x4 #-}
fmap_x4 :: Int -> Int -> IO (Arr Int)
fmap_x4 value = withArray value $ composeN 4 $ onArray value $ fmap (+1)

#if defined(ARRAY_UNBOXED)
{-# ANN createOfLast_1 (PermitPatternMatches [''RingArray.RingArray]) #-}
{-# ANN createOfLast_1 (PermitConstructions
    [ ''RingArray.RingArray
    ]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN createOfLast_1 (PermitTypeClasses [''IP]) #-}
{-# ANN createOfLast_1 (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN createOfLast_1 CheckFusion #-}
#endif
{-# NOINLINE createOfLast_1 #-}
createOfLast_1 :: Int -> Int -> IO (Arr Int)
createOfLast_1 value = withStream value (S.fold (A.createOfLast 1))

#if defined(ARRAY_UNBOXED)
{-# ANN createOfLast_10 (PermitPatternMatches [''RingArray.RingArray]) #-}
{-# ANN createOfLast_10 (PermitConstructions
    [ ''RingArray.RingArray
    ]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN createOfLast_10 (PermitTypeClasses [''IP]) #-}
{-# ANN createOfLast_10 (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN createOfLast_10 CheckFusion #-}
#endif
{-# NOINLINE createOfLast_10 #-}
createOfLast_10 :: Int -> Int -> IO (Arr Int)
createOfLast_10 value = withStream value (S.fold (A.createOfLast 10))

#if defined(ARRAY_UNBOXED)
{-# ANN createOfLast_Max (PermitPatternMatches
    [ ''RingArray.RingArray, ''SPEC, ''MutByteArray
    ]) #-}
{-# ANN createOfLast_Max (PermitConstructions
    [ ''RingArray.RingArray
    ]) #-}
#elif defined(ARRAY_GENERIC)
{-# ANN createOfLast_Max (PermitPatternMatches
    [ ''MutArray.MutArray
    ]) #-}
{-# ANN createOfLast_Max (PermitConstructions [''MutArray.MutArray]) #-}
{-# ANN createOfLast_Max (PermitTypeClasses [''IP]) #-}
{-# ANN createOfLast_Max (PermitCalls ['writeArray#, 'error]) #-}
#else
{-# ANN createOfLast_Max CheckFusion #-}
#endif
{-# NOINLINE createOfLast_Max #-}
createOfLast_Max :: Int -> Int -> IO (Arr Int)
createOfLast_Max value = withStream value (S.fold (A.createOfLast (value + 1)))

-------------------------------------------------------------------------------
-- Bench groups
-------------------------------------------------------------------------------

commonBenchmarks :: Int -> [(SpaceComplexity, Benchmark)]
commonBenchmarks size =
      [ (SpaceO_1, benchIO "scanl'_x1" $ scanl'_x1 size)
      , (SpaceO_1, benchIO "scanl1'_x1" $ scanl1'_x1 size)
      , (SpaceO_1, benchIO "fmap_x1" $ fmap_x1 size)

      , (SpaceO_1, benchIO "scanl'_x4" $ scanl'_x4 size)
      , (SpaceO_1, benchIO "scanl1'_x4" $ scanl1'_x4 size)
      , (SpaceO_1, benchIO "fmap_x4" $ fmap_x4 size)

      , (SpaceO_1, benchIO "createOfLast_1" $ createOfLast_1 size)
      , (SpaceO_1, benchIO "createOfLast_10" $ createOfLast_10 size)

      , (HeapO_n, benchIO "createOfLast_Max" $ createOfLast_Max size)
      ]
