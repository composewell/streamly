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

    -- * Internal
    , Frames
    , Top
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

-- | The innermost open node, held in the fold state separately from the
-- stack of the other open nodes. The result of each child of the node changes
-- the state of its Refold; with the node in a frame on the stack, every child
-- would allocate a new frame.
data Top s r =
      -- | No node is open.
      TopNone
      -- | The state of the Refold of the node.
    | TopOpen s
      -- | A node whose Refold returned 'Done', with its result.
    | TopDone r
      -- | A node inside a node whose Refold returned 'Done'.
    | TopSkip

-- | The state of the fold of the roots, the innermost open node, and the
-- stack of the open nodes that contain it.
data FoldTreeState c s r = FoldTreeState c (Top s r) (Frames s r)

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
            Partial rs -> Partial (FoldTreeState rs TopNone FramesEmpty)
            Done c -> Done c

    -- Push the innermost open node on the stack, when a child of it is
    -- entered.
    {-# INLINE push #-}
    push top frames =
        case top of
            TopNone -> frames
            TopOpen s -> FrameOpen s frames
            TopDone r -> FrameDone r frames
            TopSkip -> FrameSkip frames

    -- Pop the parent of the innermost open node from the stack, when the node
    -- is exited, and continue with k.
    {-# INLINE pop #-}
    pop frames k =
        case frames of
            FramesEmpty -> k TopNone FramesEmpty
            FrameOpen s rest -> k (TopOpen s) rest
            FrameDone r rest -> k (TopDone r) rest
            FrameSkip rest -> k TopSkip rest

    -- Add the result of a node to its parent, the innermost open node, or to
    -- the roots. A node whose parent is TopDone or TopSkip is skipped, so the
    -- parent of a result is TopOpen or the roots.
    {-# INLINE result #-}
    result rs top frames r =
        case top of
            TopNone -> do
                res <- rstep rs r
                return $ case res of
                    Partial rs1 -> Partial (FoldTreeState rs1 TopNone frames)
                    Done c -> Done c
            TopOpen s -> do
                res <- nstep s r
                return $ Partial $ case res of
                    Partial s1 -> FoldTreeState rs (TopOpen s1) frames
                    Done r1 -> FoldTreeState rs (TopDone r1) frames
            _ -> return $ Partial (FoldTreeState rs top frames)

    leaf b = do
        res <- ninject b
        case res of
            Partial s -> nextract s
            Done r -> return r

    skipping top =
        case top of
            TopDone _ -> True
            TopSkip -> True
            _ -> False

    step (FoldTreeState rs top frames) ev =
        case ev of
            Enter b
                | skipping top ->
                    return
                        $ Partial (FoldTreeState rs TopSkip (push top frames))
                | otherwise -> do
                    res <- ninject b
                    let frames1 = push top frames
                    return $ Partial $ case res of
                        Partial s -> FoldTreeState rs (TopOpen s) frames1
                        Done r -> FoldTreeState rs (TopDone r) frames1
            Leaf b
                | skipping top ->
                    return $ Partial (FoldTreeState rs top frames)
                | otherwise -> leaf b >>= result rs top frames
            Exit _ ->
                case top of
                    TopOpen s -> do
                        r <- nextract s
                        pop frames $ \top1 rest -> result rs top1 rest r
                    TopDone r ->
                        pop frames $ \top1 rest -> result rs top1 rest r
                    TopSkip ->
                        pop frames $ \top1 rest ->
                            return $ Partial (FoldTreeState rs top1 rest)
                    TopNone ->
                        error "refoldTreeEvents: Exit without an open node"

    extract (FoldTreeState rs _ _) = rextract rs

    final (FoldTreeState rs top frames) =
        case top of
            TopNone -> rfinal rs
            TopOpen s -> do
                r <- nextract s
                pop frames $ \top1 rest ->
                    result rs top1 rest r >>= finalNext
            TopDone r ->
                pop frames $ \top1 rest -> result rs top1 rest r >>= finalNext
            TopSkip ->
                pop frames $ \top1 rest -> final (FoldTreeState rs top1 rest)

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
