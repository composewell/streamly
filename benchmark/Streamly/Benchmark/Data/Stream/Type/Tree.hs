-- |
-- Module      : Stream.Type.Tree
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

-- | Tree shapes for the tree traversal benchmarks. A tree is held in memory as
-- two functions on node numbers: whether a node has children, and the range
-- of the numbers of its children. The root is 0. Each tree has about @size@
-- nodes.
module Stream.Type.Tree
    ( Tree (..)
    , kary
    , lambda
    , comb
    , kcomb
    ) where

import Data.Bits ((.&.))

data Tree = Tree
    { treeName :: String
    , hasChildren :: Int -> Bool
    , childRange :: Int -> (Int, Int)
    }

-- | A complete k-ary tree with nodes numbered in level order. Node n has the
-- children k * n + 1 to k * n + k if n < size / k.
{-# INLINE kary #-}
kary :: String -> Int -> Int -> Tree
kary name k size =
    Tree
        { treeName = name
        , hasChildren = (< size `div` k)
        , childRange = \n -> (k * n + 1, k * n + k)
        }

-- | Two paths from the root: the root has the children 1 and 2, and node
-- n > 0 has the single child n + 2 if n < size. The paths are the odd and
-- the even numbers. Every node except node 1 is the last child of its
-- parent.
{-# INLINE lambda #-}
lambda :: Int -> Tree
lambda size =
    Tree
        { treeName = "lambda"
        , hasChildren = (< size)
        , childRange = range
        }

    where

    range 0 = (1, 2)
    range n = (n + 2, n + 2)

-- | A path from the root in which every node has two children, the first one
-- continues the path and the second one is a leaf. The path consists of 0
-- and the odd numbers below size; node n on the path has the children n + 2
-- (n + 1 for the root) and n + 3 (n + 2 for the root).
{-# INLINE comb #-}
comb :: Int -> Tree
comb size =
    Tree
        { treeName = "comb"
        , hasChildren = \n -> n < size && (n == 0 || odd n)
        , childRange = range
        }

    where

    range 0 = (1, 2)
    range n = (n + 2, n + 3)

-- | A path from the root in which every node has k leaf children after the
-- child that continues the path. The nodes on the path are the multiples of
-- s, the smallest power of two greater than k, below about s * size / (k + 1);
-- node n on the path has the children n + s, which continues the path, to
-- n + s + k. A power of two makes the check for a node on the path a bit
-- mask; a division by k + 1 costs more than the traversal of a node.
-- @kcomb name 1@ has the shape of 'comb'.
{-# INLINE kcomb #-}
kcomb :: String -> Int -> Int -> Tree
kcomb name k size =
    Tree
        { treeName = name
        , hasChildren = \n -> n < limit && n .&. (stride - 1) == 0
        , childRange = \n -> (n + stride, n + stride + k)
        }

    where

    stride = until (> k) (* 2) 1
    limit = stride * (size `div` (k + 1))
