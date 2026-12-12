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
    , refoldTreeEvents
    , foldTreeEvents
    )
where

#include "fusion-annotations.h"

#ifdef FUSE_ANNOTATIONS
import GHC.Exts (SpecConstrAnnotation(..))
#endif
import Streamly.Internal.Data.Fold.Type (Fold(..), Step(..))
import Streamly.Internal.Data.Refold.Type (Refold(..))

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

-- | The stack of the open nodes, innermost first. The rest of the stack is a
-- field of each frame, so that a frame does not need a separate cons cell.
-- SpecConstr is disabled on it, otherwise SpecConstr specializes the step on
-- the constructors and the specializations grow without a limit.
ANN_TYPE(Frames,NoSpecConstr)
data Frames s r =
      FramesEmpty
      -- | The state of the Refold of an open node.
    | FrameOpen s (Frames s r)
      -- | An open node whose Refold returned 'Done', with its result.
    | FrameDone r (Frames s r)
      -- | An open node inside a node whose Refold returned 'Done'.
    | FrameSkip (Frames s r)

-------------------------------------------------------------------------------
-- Folds
-------------------------------------------------------------------------------

-- | The state of the fold of the roots, and the stack of the open nodes.
data FoldTreeState c s r = FoldTreeState c (Frames s r)

-- | @refoldTreeEvents node roots@ folds a stream of 'TreeEvent's bottom up.
-- For a node @b@, the inject function of the 'Refold' @node@ is called with
-- @b@, step is called with the result of each child of the node, and extract
-- returns the result of the node. The results of the roots are folded by
-- @roots@.
--
-- If inject or step returns 'Done', the value in 'Done' is the result of the
-- node, and the events of the remaining descendants of the node are consumed
-- without calling the 'Refold'.
--
-- The events are in depth first order, so the open nodes are the ancestors of
-- the current node, one for each level of the path from its root. The fold
-- holds the state of the 'Refold' for each open node, so its memory use is
-- proportional to the depth of the tree.
--
-- An 'Exit' ends the innermost open node; its label is not checked against
-- the label of the 'Enter'. 'Streamly.Internal.Data.Stream.validateTreeEvents'
-- checks the labels. The fold raises an exception on an 'Exit' when
-- there is no open node. If the fold ends while nodes are open, at the end of
-- the stream or when a combinator such as 'Fold.take' ends it, the open nodes
-- are ended as if their 'Exit' had been seen, so a prefix of the events gives
-- the corresponding part of the tree. If the roots fold returns 'Done', the
-- fold stops and the rest of the stream is not consumed.
--
-- The sum of the nodes of each tree:
--
-- >>> import qualified Streamly.Internal.Data.Refold.Type as Refold
-- >>> sumTree = Fold.refoldTreeEvents (Refold.foldl' (+)) Fold.toList
-- >>> events = [Fold.Enter 1, Fold.Leaf 2, Fold.Exit 1, Fold.Leaf 5]
-- >>> Stream.fold sumTree (Stream.fromList events)
-- [3,5]
--
-- Rebuild a "Data.Tree" forest:
--
-- >>> import Data.Tree (Tree(..))
-- >>> inject b = pure (Fold.Partial (b, []))
-- >>> step (b, ts) t = pure (Fold.Partial (b, t : ts))
-- >>> extract (b, ts) = pure (Node b (reverse ts))
-- >>> node = Refold.Refold step inject extract
-- >>> toForest = Fold.refoldTreeEvents node Fold.toList
-- >>> events = [Fold.Enter 1, Fold.Leaf 2, Fold.Exit 1]
-- >>> Stream.fold toForest (Stream.fromList events)
-- [Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []}]}]
--
-- /Pre-release/
{-# INLINE refoldTreeEvents #-}
refoldTreeEvents :: Monad m =>
    Refold m b r r -> Fold m r c -> Fold m (TreeEvent b) c
refoldTreeEvents
    (Refold nstep ninject nextract) (Fold rstep rinitial rextract rfinal) =
    Fold step initial extract final

    where

    initial = do
        res <- rinitial
        return $ case res of
            Partial rs -> Partial (FoldTreeState rs FramesEmpty)
            Done c -> Done c

    -- Add the result of a node to its parent, or to the roots. A node whose
    -- parent is FrameDone or FrameSkip is skipped, so the parent of a result
    -- is FrameOpen or the roots.
    {-# INLINE result #-}
    result rs frames r =
        case frames of
            FramesEmpty -> do
                res <- rstep rs r
                return $ case res of
                    Partial rs1 -> Partial (FoldTreeState rs1 FramesEmpty)
                    Done c -> Done c
            FrameOpen s rest -> do
                res <- nstep s r
                return $ Partial $ FoldTreeState rs $ case res of
                    Partial s1 -> FrameOpen s1 rest
                    Done r1 -> FrameDone r1 rest
            _ -> return $ Partial (FoldTreeState rs frames)

    leaf b = do
        res <- ninject b
        case res of
            Partial s -> nextract s
            Done r -> return r

    skipping frames =
        case frames of
            FrameDone _ _ -> True
            FrameSkip _ -> True
            _ -> False

    step (FoldTreeState rs frames) ev =
        case ev of
            Enter b
                | skipping frames ->
                    return $ Partial (FoldTreeState rs (FrameSkip frames))
                | otherwise -> do
                    res <- ninject b
                    return $ Partial $ FoldTreeState rs $ case res of
                        Partial s -> FrameOpen s frames
                        Done r -> FrameDone r frames
            Leaf b
                | skipping frames ->
                    return $ Partial (FoldTreeState rs frames)
                | otherwise -> leaf b >>= result rs frames
            Exit _ ->
                case frames of
                    FrameOpen s rest -> nextract s >>= result rs rest
                    FrameDone r rest -> result rs rest r
                    FrameSkip rest ->
                        return $ Partial (FoldTreeState rs rest)
                    FramesEmpty ->
                        error "refoldTreeEvents: Exit without an open node"

    extract (FoldTreeState rs _) = rextract rs

    final (FoldTreeState rs frames) =
        case frames of
            FramesEmpty -> rfinal rs
            FrameOpen s rest -> nextract s >>= result rs rest >>= finalNext
            FrameDone r rest -> result rs rest r >>= finalNext
            FrameSkip rest -> final (FoldTreeState rs rest)

    finalNext res =
        case res of
            Partial st -> final st
            Done c -> return c

-- | @foldTreeEvents node roots@ folds the results of the children of a node
-- @b@ with the fold @node b@. The results of the roots are folded by @roots@.
--
-- Definition:
--
-- > foldTreeEvents node =
-- >     Fold.refoldTreeEvents
-- >         (Refold.Refold
-- >             (\f r -> Partial <$> Fold.snoc f r)
-- >             (pure . Partial . node)
-- >             Fold.finalM)
--
-- The number of nodes of each tree:
--
-- >>> size = Fold.foldTreeEvents (\_ -> (+ 1) <$> Fold.sum) Fold.toList
-- >>> tree1 = [Fold.Enter 1, Fold.Leaf 2, Fold.Enter 3, Fold.Leaf 4]
-- >>> events = tree1 ++ [Fold.Exit 3, Fold.Exit 1, Fold.Leaf 5]
-- >>> Stream.fold size (Stream.fromList events)
-- [4,1]
--
-- 'refoldTreeEvents' is faster: 'Fold.snoc' allocates a new 'Fold' for
-- every child. 'refoldTreeEvents' also does not call the 'Refold' for the
-- descendants of a node whose 'Refold' has returned 'Done'; 'foldTreeEvents'
-- computes the results of such descendants and discards them.
--
-- /Pre-release/
{-# INLINE foldTreeEvents #-}
foldTreeEvents :: Monad m =>
    (b -> Fold m r r) -> Fold m r c -> Fold m (TreeEvent b) c
foldTreeEvents node =
    refoldTreeEvents
        (Refold
            (\f r -> Partial <$> Fold.snoc f r)
            (return . Partial . node)
            Fold.finalM)
