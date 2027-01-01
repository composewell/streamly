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

{-# NOINLINE scanl'_x1 #-}
scanl'_x1 :: Int -> Int -> IO (Arr Int)
scanl'_x1 value =
    withArray value
        $ composeN 1 $ onArray value $ S.scanl (Scanl.scanl' (+) 0)

{-# NOINLINE scanl'_x4 #-}
scanl'_x4 :: Int -> Int -> IO (Arr Int)
scanl'_x4 value =
    withArray value
        $ composeN 4 $ onArray value $ S.scanl (Scanl.scanl' (+) 0)

{-# NOINLINE scanl1'_x1 #-}
scanl1'_x1 :: Int -> Int -> IO (Arr Int)
scanl1'_x1 value =
    withArray value $ composeN 1 $ onArray value $ Stream.scanl1' (+)

{-# NOINLINE scanl1'_x4 #-}
scanl1'_x4 :: Int -> Int -> IO (Arr Int)
scanl1'_x4 value =
    withArray value $ composeN 4 $ onArray value $ Stream.scanl1' (+)

{-# NOINLINE fmap_x1 #-}
fmap_x1 :: Int -> Int -> IO (Arr Int)
fmap_x1 value = withArray value $ composeN 1 $ onArray value $ fmap (+1)

{-# NOINLINE fmap_x4 #-}
fmap_x4 :: Int -> Int -> IO (Arr Int)
fmap_x4 value = withArray value $ composeN 4 $ onArray value $ fmap (+1)

{-# NOINLINE createOfLast_1 #-}
createOfLast_1 :: Int -> Int -> IO (Arr Int)
createOfLast_1 value = withStream value (S.fold (A.createOfLast 1))

{-# NOINLINE createOfLast_10 #-}
createOfLast_10 :: Int -> Int -> IO (Arr Int)
createOfLast_10 value = withStream value (S.fold (A.createOfLast 10))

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
