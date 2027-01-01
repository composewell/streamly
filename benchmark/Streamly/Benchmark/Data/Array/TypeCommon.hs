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

{-# NOINLINE createOf #-}
createOf :: Int -> Int -> IO (Arr Int)
createOf = sourceIntFromTo

{-# NOINLINE createOf_Unfoldr #-}
createOf_Unfoldr :: Int -> Int -> IO (Arr Int)
createOf_Unfoldr value n =
    let step cnt =
            if cnt > n + value
            then Nothing
            else Just (cnt, cnt + 1)
    in S.fold (A.createOf value) $ S.unfoldr step n

{-# NOINLINE createOf_FromList #-}
createOf_FromList :: Int -> Int -> IO (Arr Int)
createOf_FromList value n =
    S.fold (A.createOf value) $ S.fromList [n..n+value]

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

{-# NOINLINE read_ReadInstance #-}
read_ReadInstance :: Int -> Int -> IO (Arr Int)
read_ReadInstance value n =
    let testStr = "fromList " ++ show [n..n+value]
    in return $! parseInstance testStr


{-# NOINLINE show_ShowInstance #-}
show_ShowInstance :: Int -> Int -> IO P.String
show_ShowInstance value = withArray value (return . showInstance)

{-# NOINLINE eq_EqInstance #-}
eq_EqInstance :: Int -> Int -> IO Bool
eq_EqInstance value = withArray value $ \src -> return (src == src)

{-# NOINLINE notEq_EqInstance #-}
notEq_EqInstance :: Int -> Int -> IO Bool
notEq_EqInstance value = withArray value $ \src -> return (src P./= src)

{-# NOINLINE lt_OrdInstance #-}
lt_OrdInstance :: Int -> Int -> IO Bool
lt_OrdInstance value = withArray value $ \src -> return (src P.< src)

{-# NOINLINE min_OrdInstance #-}
min_OrdInstance :: Int -> Int -> IO (Arr Int)
min_OrdInstance value = withArray value $ \src -> return (P.min src src)

{-# INLINE showInstance #-}
showInstance :: Arr Int -> P.String
showInstance = P.show

{-# NOINLINE foldl'_Reader #-}
foldl'_Reader :: Int -> Int -> IO Int
foldl'_Reader value =
    withArray value $ S.fold (Fold.foldl' (+) 0) . S.unfold A.reader

-------------------------------------------------------------------------------
-- Elimination
-------------------------------------------------------------------------------

{-# NOINLINE reader #-}
reader :: Int -> Int -> IO ()
reader value = withArray value $ S.fold Fold.drain . S.unfold A.reader

{-# NOINLINE readRev #-}
readRev :: Int -> Int -> IO ()
readRev value = withArray value $ S.fold Fold.drain . A.readRev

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
