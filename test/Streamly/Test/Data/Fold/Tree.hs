-- |
-- Module      : Streamly.Test.Data.Fold.Tree
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Test.Data.Fold.Tree (main) where

import Control.Exception (ErrorCall(..), try)
import Data.Tree (Tree(..))
import Streamly.Internal.Data.Fold (Fold, Step(..), TreeEvent(..))
import Streamly.Internal.Data.Refold.Type (Refold(..))
import Test.QuickCheck
    (Gen, Property, choose, elements, forAll, frequency, ioProperty, oneof
    , sized, sublistOf, vectorOf, (===))

import qualified Streamly.Internal.Data.Fold as Fold
import qualified Streamly.Internal.Data.Stream as Stream

import Test.Hspec
import Test.Hspec.QuickCheck (prop)

-- | The events of the tree 1 -> [2 -> [4, 5], 3 -> [6, 7]].
events :: [TreeEvent Int]
events =
    [ Enter 1, Enter 2, Leaf 4, Leaf 5, Exit 2
    , Enter 3, Leaf 6, Leaf 7, Exit 3, Exit 1
    ]

toForest :: Monad m => Fold m (TreeEvent b) [Tree b]
toForest =
    Fold.refoldTreeEvents
        (Refold
            (\(b, ts) t -> return $ Partial (b, t : ts))
            (\b -> return $ Partial (b, []))
            (\(b, ts) -> return (Node b (reverse ts))))
        Fold.toList

-- | Each node after its children.
postOrder :: Monad m => Fold m (TreeEvent Int) [Int]
postOrder =
    Fold.refoldTreeEvents
        (Refold
            (\(b, xs) r -> return $ Partial (b, xs ++ r))
            (\b -> return $ Partial (b, []))
            (\(b, xs) -> return (xs ++ [b])))
        Fold.mconcat

foldEvents :: Fold IO (TreeEvent Int) b -> [TreeEvent Int] -> IO b
foldEvents f = Stream.fold f . Stream.fromList

testPostOrder :: Expectation
testPostOrder =
    foldEvents postOrder events `shouldReturn` [4, 5, 2, 6, 7, 3, 1]

-- The result of each root goes to the roots fold.
testRoots :: Expectation
testRoots =
    foldEvents size (events ++ [Leaf 8] ++ events)
        `shouldReturn` [7, 1, 7 :: Int]

    where

    size = Fold.foldTreeEvents (\_ -> (+ 1) <$> Fold.sum) Fold.toList

-- The label of Exit is not checked.
testExitLabel :: Expectation
testExitLabel =
    foldEvents toForest [Enter 1, Enter 2, Exit 1, Exit 2]
        `shouldReturn` [Node 1 [Node 2 []]]

-- The open nodes are ended when the stream ends.
testPrefix :: Expectation
testPrefix =
    foldEvents toForest (take 3 events)
        `shouldReturn` [Node 1 [Node 2 [Node 4 []]]]

-- The open nodes are ended when Fold.take ends the fold.
testFoldTake :: Expectation
testFoldTake =
    foldEvents (Fold.take 3 toForest) events
        `shouldReturn` [Node 1 [Node 2 [Node 4 []]]]

testExitWithoutEnter :: Expectation
testExitWithoutEnter =
    foldEvents toForest [Leaf 1, Exit 1] `shouldThrow` anyErrorCall

-- The fold stops when the roots fold stops, before the Exit without an
-- Enter.
testRootsDone :: Expectation
testRootsDone =
    foldEvents
        (Fold.foldTreeEvents (\_ -> Fold.sum) (Fold.take 1 Fold.toList))
        [Leaf 1, Leaf 2, Exit 3]
        `shouldReturn` [0 :: Int]

-- The fold of a node stops after the first child; the results of the other
-- children are discarded.
testNodeDone :: Expectation
testNodeDone =
    foldEvents
        (Fold.foldTreeEvents
            (\b -> (+ b) <$> Fold.take 1 Fold.sum) Fold.toList)
        events
        `shouldReturn` [1 + 2 + 4]

-- | The sum of a node and the results of its children, with the Refold of a
-- node returning 'Done' on inject if @stop@ is true for the node, or on step
-- after @n@ children.
sumUpTo :: Monad m => (Int -> Bool) -> Int -> Refold m Int Int Int
sumUpTo stop n = Refold step inject extract

    where

    inject b
        | stop b = return $ Done 0
        | n == 0 = return $ Done b
        | otherwise = return $ Partial (b, 0)

    step (acc, k) r
        | k + 1 == n = return $ Done (acc + r)
        | otherwise = return $ Partial (acc + r, k + 1)

    extract (acc, _) = return acc

-- When step returns 'Done', the remaining children are skipped. With one
-- child for each node: 1 + (2 + 4).
testRefoldStepDone :: Expectation
testRefoldStepDone =
    foldEvents
        (Fold.refoldTreeEvents (sumUpTo (const False) 1) Fold.toList)
        events
        `shouldReturn` [1 + 2 + 4]

-- When inject returns 'Done', the descendants of the node are skipped. The
-- subtree of 2 gives 0: 1 + 0 + (3 + 6 + 7).
testRefoldInjectDone :: Expectation
testRefoldInjectDone =
    foldEvents
        (Fold.refoldTreeEvents (sumUpTo (== 2) 10) Fold.toList)
        events
        `shouldReturn` [1 + 3 + 6 + 7]

-------------------------------------------------------------------------------
-- Property: comparison with a reference model
-------------------------------------------------------------------------------

-- | The events of a forest with labels 0 to 9. A node without children is
-- either a 'Leaf' or an 'Enter' followed by an 'Exit'. The label of an 'Exit'
-- differs from the label of its 'Enter' in about one case in four.
genForest :: Gen [TreeEvent Int]
genForest = sized $ \n -> do
    m <- choose (0, 4)
    concat <$> vectorOf m (genNode n)

    where

    genNode n = do
        b <- choose (0, 9)
        k <- if n <= 1 then return 0 else choose (0, 3)
        leaf <- elements [False, True]
        if k == 0 && leaf
        then return [Leaf b]
        else do
            cs <- vectorOf k (genNode ((n - 1) `div` max 1 k))
            e <- frequency [(3, return b), (1, choose (0, 9))]
            return $ Enter b : concat cs ++ [Exit e]

-- | A forest, unchanged, cut at a random position, with an 'Exit' inserted at
-- a random position, or with a random event deleted.
genEvents :: Gen [TreeEvent Int]
genEvents = do
    evs <- genForest
    let len = length evs
    oneof
        [ return evs
        , (`take` evs) <$> choose (0, len)
        , do
            i <- choose (0, len)
            e <- choose (0, 9)
            let (xs, ys) = splitAt i evs
            return $ xs ++ [Exit e] ++ ys
        , do
            i <- choose (0, len)
            let (xs, ys) = splitAt i evs
            return $ xs ++ drop 1 ys
        ]

exitError :: String
exitError = "refoldTreeEvents: Exit without an open node"

-- | Parse the first tree of a forest. The labels of 'Exit' are ignored. If
-- the events end before the 'Exit' of a node, the node is ended there.
parseTree :: [TreeEvent Int] -> Either String (Tree Int, [TreeEvent Int])
parseTree evs =
    case evs of
        Leaf b : rest -> Right (Node b [], rest)
        Enter b : rest -> do
            (ts, rest1) <- children rest
            Right (Node b ts, rest1)
        Exit _ : _ -> Left exitError
        [] -> error "parseTree: no events"

    where

    children xs =
        case xs of
            [] -> Right ([], [])
            Exit _ : rest -> Right ([], rest)
            _ -> do
                (t, rest) <- parseTree xs
                (ts, rest1) <- children rest
                Right (t : ts, rest1)

-- | The result of 'sumUpTo' for a tree.
sumTree :: (Int -> Bool) -> Int -> Tree Int -> Int
sumTree stop n (Node b ts)
    | stop b = 0
    | otherwise = b + sum (map (sumTree stop n) (take n ts))

-- | The result of 'sumUpTo' for each tree of the events, with the roots fold
-- stopping after @roots@ trees. The rest of the events is not parsed after
-- the roots fold has stopped.
model ::
    (Int -> Bool) -> Int -> Maybe Int -> [TreeEvent Int] -> Either String [Int]
model stop n roots = go [] roots

    where

    go acc (Just 0) _ = Right (reverse acc)
    go acc _ [] = Right (reverse acc)
    go acc k evs = do
        (t, rest) <- parseTree evs
        go (sumTree stop n t : acc) (subtract 1 <$> k) rest

-- | 'refoldTreeEvents' and 'foldTreeEvents' with the same results as 'model'.
-- The node fold of 'foldTreeEvents' does not skip the descendants of a node
-- that has stopped, but the results are the same. Each fold is ended by
-- 'Fold.take' after @k@ events, which gives the same results as the model
-- for the first @k@ events.
propModel :: Property
propModel =
    forAll genEvents $ \evs ->
    forAll (sublistOf [0 .. 9]) $ \stops ->
    forAll (elements [0, 1, 2, 100]) $ \n ->
    forAll (elements [Nothing, Just 0, Just 1, Just 2]) $ \roots ->
    forAll (elements [Nothing, Just 0, Just 3, Just 10]) $ \k ->
        let stop = (`elem` stops)
            rootsFold = maybe Fold.toList (`Fold.take` Fold.toList) roots
            limit :: Monad m => Fold m a b -> Fold m a b
            limit = maybe id Fold.take k
            refold = limit $ Fold.refoldTreeEvents (sumUpTo stop n) rootsFold
            node b
                | stop b = Fold.fromPure 0
                | otherwise = (+ b) <$> Fold.take n Fold.sum
            fold = limit $ Fold.foldTreeEvents node rootsFold
            expected = model stop n roots (maybe id take k evs)
         in ioProperty $ do
            r1 <- run refold evs
            r2 <- run fold evs
            return $ (r1, r2) === (expected, expected)

    where

    run f evs = do
        r <- try (foldEvents f evs)
        return $ case r of
            Left (ErrorCall msg) -> Left msg
            Right xs -> Right xs

moduleName :: String
moduleName = "Data.Fold.Tree"

main :: IO ()
main = hspec $ do
    describe moduleName $ do
        it "refoldTreeEvents post-order" testPostOrder
        it "foldTreeEvents roots" testRoots
        it "Exit label is not checked" testExitLabel
        it "refoldTreeEvents prefix" testPrefix
        it "Fold.take ends the open nodes" testFoldTake
        it "Exit without Enter" testExitWithoutEnter
        it "roots fold stops" testRootsDone
        it "node fold stops" testNodeDone
        it "Refold step returns Done" testRefoldStepDone
        it "Refold inject returns Done" testRefoldInjectDone
        prop "same results as the reference model" propModel
