{-# LANGUAGE CPP #-}
-- |
-- Module      : Streamly.Internal.Data.Fold.Tree
-- Copyright   : (c) 2026 Composewell Technologies
-- License     : BSD-3-Clause
-- Maintainer  : streamly@composewell.com
-- Stability   : experimental
-- Portability : GHC
--
-- Folds that reconstruct a tree from a stream of 'TreeEvent's, the events of
-- a depth first traversal, and compute a value for each node from the values
-- of its children.

module Streamly.Internal.Data.Fold.Tree
    (
      TreeEvent (..)
    , foldTreeEventsWith
    , foldTreeEvents
    )
where

import GHC.Exts (SpecConstrAnnotation(..))
import Streamly.Internal.Data.Fold.Type (Fold(..), Step(..))

import qualified Streamly.Internal.Data.Fold.Type as Fold

#include "DocTestDataFold.hs"

-------------------------------------------------------------------------------
-- Events
-------------------------------------------------------------------------------

-- | An event of a depth first traversal of a tree. 'Enter' is output for a
-- node that has children, before its children, and 'Exit' for the same node
-- after its children. 'Leaf' is output for a node without children.
--
-- The events specify the tree: the children of a node are the nodes output
-- at the top level between its 'Enter' and its 'Exit'.
--
-- 'Exit' carries the label of its node, so that a consumer can process a node
-- after its children without keeping a stack of the open nodes. For example,
-- the post-order traversal of a stream of events is @Stream.mapMaybe f@,
-- where @f@ returns @Just x@ for @Leaf x@ and @Exit x@, and 'Nothing' for
-- @Enter x@. A producer of the events keeps the label of each open node in
-- memory until its 'Exit', one label for each level of the current path.
data TreeEvent b = Enter b | Leaf b | Exit b
    deriving (Eq, Show, Functor)

-- | The stack of the open nodes, innermost first. SpecConstr is disabled on
-- it, otherwise SpecConstr specializes the step on the list constructors and
-- the specializations grow without a limit.
{-# ANN type List NoSpecConstr #-}
newtype List a = List [a]

-------------------------------------------------------------------------------
-- Folds
-------------------------------------------------------------------------------

-- | The state of the fold of the roots, and the accumulators of the open
-- nodes.
data FoldTreeState c s = FoldTreeState c (List s)

-- | @foldTreeEventsWith begin add end roots@ folds a stream of 'TreeEvent's
-- bottom up. For a node @b@, @begin b@ returns the accumulator of the node,
-- @add@ adds the result of each child of the node to the accumulator, and
-- @end@ returns the result of the node from the accumulator. The results of
-- the roots are folded by @roots@.
--
-- The fold holds the accumulators of the open nodes, one for each level of
-- the current path.
--
-- If the stream ends before the 'Exit' of an open node, the open nodes are
-- ended as if their 'Exit' had been seen, so a prefix of the events gives
-- the corresponding part of the tree. The fold raises an exception on an
-- 'Exit' when there is no open node.
--
-- Rebuild a "Data.Tree" forest:
--
-- >>> import Data.Tree (Tree(..))
-- >>> begin b = pure (b, [])
-- >>> add (b, ts) t = pure (b, t : ts)
-- >>> end (b, ts) = pure (Node b (reverse ts))
-- >>> toForest = Fold.foldTreeEventsWith begin add end Fold.toList
-- >>> events = [Fold.Enter 1, Fold.Leaf 2, Fold.Exit 1]
-- >>> Stream.fold toForest (Stream.fromList events)
-- [Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []}]}]
--
-- /Pre-release/
{-# INLINE foldTreeEventsWith #-}
foldTreeEventsWith :: Monad m =>
       (b -> m s)
    -> (s -> r -> m s)
    -> (s -> m r)
    -> Fold m r c
    -> Fold m (TreeEvent b) c
foldTreeEventsWith begin add end (Fold rstep rinitial rextract rfinal) =
    Fold step initial extract final

    where

    initial = do
        res <- rinitial
        return $ case res of
            Partial rs -> Partial (FoldTreeState rs (List []))
            Done c -> Done c

    -- Add the result of a node to its parent, or to the roots.
    {-# INLINE result #-}
    result rs stack r =
        case stack of
            [] -> do
                res <- rstep rs r
                return $ case res of
                    Partial rs1 -> Partial (FoldTreeState rs1 (List []))
                    Done c -> Done c
            s : ss -> do
                s1 <- add s r
                return $ Partial (FoldTreeState rs (List (s1 : ss)))

    step (FoldTreeState rs (List stack)) ev =
        case ev of
            Enter b -> do
                s <- begin b
                return $ Partial (FoldTreeState rs (List (s : stack)))
            Leaf b -> begin b >>= end >>= result rs stack
            Exit _ ->
                case stack of
                    s : ss -> end s >>= result rs ss
                    [] -> error "foldTreeEventsWith: Exit without an open node"

    extract (FoldTreeState rs _) = rextract rs

    final (FoldTreeState rs (List stack)) =
        case stack of
            [] -> rfinal rs
            s : ss -> do
                res <- end s >>= result rs ss
                case res of
                    Partial st -> final st
                    Done c -> return c

-- | @foldTreeEvents node roots@ folds the results of the children of a node
-- @b@ with the fold @node b@. The results of the roots are folded by @roots@.
--
-- Definition:
--
-- > foldTreeEvents node =
-- >     Fold.foldTreeEventsWith (pure . node) Fold.snoc Fold.finalM
--
-- The number of nodes of each tree:
--
-- >>> size = Fold.foldTreeEvents (\_ -> (+ 1) <$> Fold.sum) Fold.toList
-- >>> tree1 = [Fold.Enter 1, Fold.Leaf 2, Fold.Enter 3, Fold.Leaf 4]
-- >>> events = tree1 ++ [Fold.Exit 3, Fold.Exit 1, Fold.Leaf 5]
-- >>> Stream.fold size (Stream.fromList events)
-- [4,1]
--
-- 'foldTreeEventsWith' is faster: 'Fold.snoc' allocates a new 'Fold' for
-- every child.
--
-- /Pre-release/
{-# INLINE foldTreeEvents #-}
foldTreeEvents :: Monad m =>
    (b -> Fold m r r) -> Fold m r c -> Fold m (TreeEvent b) c
foldTreeEvents node = foldTreeEventsWith (return . node) Fold.snoc Fold.finalM
