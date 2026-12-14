-- |
-- Module      : Stream.Type.Tree
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com

-- | Tree shapes for the tree traversal benchmarks. A tree is held in memory as
-- two functions on node numbers: whether a node has children, and the range
-- of the numbers of its children. The root is 0. Each tree has about @size@
-- nodes.
--
-- The functions use only @size@, literals and the node number. A value
-- computed from @size@ outside the function, such as @size `div` k@, is a
-- thunk; the compiled traversal loop can evaluate the thunk again at every
-- node, which costs an indirect jump per node.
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
        , hasChildren = \n -> k * n + k <= size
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
-- child that continues the path. stride must be a power of two greater than
-- k. The nodes on the path are the first size `div` (k + 1) multiples of
-- stride, starting at 0; node n on the path has the children n + stride,
-- which continues the path, to n + stride + k. Because stride is a power of
-- two, the check for a node on the path is a bit mask; a division by k + 1
-- costs more than the traversal of a node. stride is an argument, not
-- computed from k, so that it is a literal in the generated code.
-- @kcomb name 1 2@ has the shape of 'comb'.
{-# INLINE kcomb #-}
kcomb :: String -> Int -> Int -> Int -> Tree
kcomb name k stride size =
    Tree
        { treeName = name
        , hasChildren = \n ->
            n .&. (stride - 1) == 0 && (k + 1) * (n `quot` stride + 1) <= size
        , childRange = \n -> (n + stride, n + stride + k)
        }
