-- |
-- Module      : Streamly.Test.Data.Fold.Tree
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC

module Streamly.Test.Data.Fold.Tree (main) where

import Data.Tree (Tree(..))
import Streamly.Internal.Data.Fold (Fold, TreeEvent(..))

import qualified Streamly.Internal.Data.Fold as Fold
import qualified Streamly.Internal.Data.Stream as Stream

import Test.Hspec

-- | The events of the tree 1 -> [2 -> [4, 5], 3 -> [6, 7]].
events :: [TreeEvent Int]
events =
    [ Enter 1, Enter 2, Leaf 4, Leaf 5, Exit 2
    , Enter 3, Leaf 6, Leaf 7, Exit 3, Exit 1
    ]

toForest :: Monad m => Fold m (TreeEvent b) [Tree b]
toForest =
    Fold.foldTreeEventsWith
        (\b -> return (b, []))
        (\(b, ts) t -> return (b, t : ts))
        (\(b, ts) -> return (Node b (reverse ts)))
        Fold.toList

-- | Each node after its children.
postOrder :: Monad m => Fold m (TreeEvent Int) [Int]
postOrder =
    Fold.foldTreeEventsWith
        (\b -> return (b, []))
        (\(b, xs) r -> return (b, xs ++ r))
        (\(b, xs) -> return (xs ++ [b]))
        Fold.mconcat

foldEvents :: Fold IO (TreeEvent Int) b -> [TreeEvent Int] -> IO b
foldEvents f = Stream.fold f . Stream.fromList

testPostOrder :: Expectation
testPostOrder =
    foldEvents postOrder events `shouldReturn` [4, 5, 2, 6, 7, 3, 1]

-- The result of each root goes to the roots fold.
testRoots :: Expectation
testRoots =
    foldEvents size (events ++ [Leaf 8] ++ events) `shouldReturn` [7, 1, 7 :: Int]

    where

    size = Fold.foldTreeEvents (\_ -> (+ 1) <$> Fold.sum) Fold.toList

-- The open nodes are ended when the stream ends.
testPrefix :: Expectation
testPrefix =
    foldEvents toForest (take 3 events)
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

moduleName :: String
moduleName = "Data.Fold.Tree"

main :: IO ()
main = hspec $ do
    describe moduleName $ do
        it "foldTreeEventsWith post-order" testPostOrder
        it "foldTreeEvents roots" testRoots
        it "foldTreeEventsWith prefix" testPrefix
        it "Exit without Enter" testExitWithoutEnter
        it "roots fold stops" testRootsDone
        it "node fold stops" testNodeDone
