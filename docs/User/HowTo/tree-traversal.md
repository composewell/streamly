# Tree Traversal

Streamly does not have a tree data type. A tree is given by its roots, a
stream of nodes, and a function that generates the children of a node. A
traversal combinator outputs the roots and all their descendants as a stream,
in a fixed order. The tree is not built in memory: the traversal stores only
the streams and nodes that its order needs. Similarly a tree is created by a
function that writes a parent node from a stream of children.

`parConcatIterate` is exported by `Streamly.Data.Stream.Prelude`. The other
combinators in this document are pre-release: they are exported by
`Streamly.Internal.Data.Stream`, `Streamly.Internal.Data.StreamK` and
`Streamly.Internal.Data.Fold`, and their names and signatures may change
before they are released. The `Refold` type used by some of them is in
`Streamly.Internal.Data.Refold.Type`.

[Tree Traversal Performance](tree-traversal-performance.md) compares the time
and memory of the combinators, and describes how the timings in this guide are
measured. [Concurrent Tree Traversal](tree-traversal-concurrent.md) describes
`parConcatIterate`. [Data.Tree Equivalents](tree-traversal-data-tree.md) gives
the streamly versions of the functions of `Data.Tree`.

## The example tree

The examples use this tree. The children of each node are generated in the
order shown; 5, 7, 8 and 9 are leaves.

```
1
|-- 2
|   |-- 4
|   |   `-- 8
|   `-- 5
`-- 3
    |-- 6
    |   `-- 9
    `-- 7
```

```haskell docspec
>>> import Data.IORef (atomicModifyIORef', newIORef)
>>> import Streamly.Data.Stream (Stream)
>>> import Streamly.Internal.Data.Stream (TreeEvent(..))
>>> import qualified Data.Set as Set
>>> import qualified Streamly.Internal.Data.Fold as Fold
>>> import qualified Streamly.Internal.Data.Refold.Type as Refold
>>> import qualified Streamly.Internal.Data.Stream as Stream
>>> import qualified Streamly.Internal.Data.StreamK as StreamK
>>> import qualified Streamly.Internal.Data.Unfold as Unfold
>>> :{
children :: Int -> [Int]
children n =
    case n of
        1 -> [2, 3]
        2 -> [4, 5]
        3 -> [6, 7]
        4 -> [8]
        6 -> [9]
        _ -> []
:}
```

## Generating a tree

### The concat form

```
concatIterate :: Monad m =>
    (a -> Maybe (Stream m a)) -> Stream m a -> Stream m a
```

The function returns the stream of the children of a node, or `Nothing` for a
leaf. The output is a depth first traversal of the tree:

```haskell docspec
>>> :{
next :: Int -> Maybe (Stream IO Int)
next n =
    case children n of
        [] -> Nothing
        xs -> Just (Stream.fromList xs)
:}

>>> Stream.toList $ Stream.concatIterate next (Stream.fromPure 1)
[1,2,4,8,5,3,6,9,7]
```

### Leaf nodes

Return `Nothing` for a leaf, not `Just Stream.nil`. The traversal then does not
create a stream for a leaf, and a breadth first traversal does not store the
leaves. The gain grows with the fraction of nodes that are leaves: on a
complete 1000-ary tree, the depth first traversal takes 1.7 ns per node with
`Nothing` and 7.1 ns with `Just`, the breadth first one 3.3 ns and 125 ns.

### The unfold form

```
unfoldIterateMaybe :: Monad m =>
    (b -> Maybe a) -> Unfold m a b -> Stream m b -> Stream m b
```

The function (first argument) returns the seed from which the `Unfold`
generates the children of a node, or `Nothing` for a leaf:

```haskell docspec
>>> seed n = if null (children n) then Nothing else Just n
>>> unf = Unfold.lmap children Unfold.fromList
>>> dfs = Stream.unfoldIterateMaybe seed unf (Stream.fromPure 1)
>>> Stream.toList dfs
[1,2,4,8,5,3,6,9,7]
```

### Unfold vs Concat

In the concat form, the iterating function takes a node and returns a
`Stream` of its children. In the unfold form, `Unfold m a b` is the
function that generates the children of every non-leaf node.  The step
function and the state type of the `Unfold` are the same for every node;
the seed determines only the initial state.

The two forms can express the same traversals. The concat form is easier
to program: the function can build the children stream with any `Stream`
combinators, or call a function that already returns the stream. The
unfold form is faster when its `Unfold` generates the children directly,
such as `Dir.eitherReaderPaths`; on trees held in memory it is 6 to 13
times faster.

<!--
The concat form is the
unfold form with the children stream as the seed:

```
concatIterate f = unfoldIterateMaybe f Unfold.fromStream
```

The converse is also true:

```
unfoldIterateMaybe f u = concatIterate (fmap (Stream.unfold u) . f)
```

`Stream.concatMap` and `Stream.unfoldEach` are related in the same way:
`Stream.concatMap f = Stream.unfoldEach Unfold.fromStream . fmap f`.
-->

### Directory Traversal

In the Unfold, the seed type is a directory, and it can differ from the
node type which could be a directory or a file. In a directory traversal
the nodes are `Either Path Path`, `Left` for a directory and `Right` for
a file, and the unfold `Dir.eitherReaderPaths` reads a directory given
its `Path`:

```
import qualified Streamly.Internal.FileSystem.DirIO as Dir

listDir :: Path -> Stream IO (Either Path Path)
listDir dir =
    Stream.unfoldIterateMaybe
        (either Just (const Nothing))
        (Dir.eitherReaderPaths id)
        (Stream.fromPure (Left dir))
```

The concat version uses `Dir.readEitherPaths`, which returns a stream:

```
Stream.concatIterate
    (either (Just . Dir.readEitherPaths id) (const Nothing))
    (Stream.fromPure (Left dir))
```

`Stream.catRights` on the output gives the files only, and `Stream.catLefts`
the directories only.

### Traversal orders

The outputs in the table are for the example tree:

```
1
|-- 2
|   |-- 4
|   |   `-- 8
|   `-- 5
`-- 3
    |-- 6
    |   `-- 9
    `-- 7
```

| Order | Concat | Unfold | Output on the example tree |
|---|---|---|---|
| DFS | `concatIterate` | `unfoldIterateMaybe` | 1 2 4 8 5 3 6 9 7 |
| DFS, less memory | `concatIterate_` | `unfoldIterateMaybe_` | 1 2 4 8 5 3 6 9 7 |
| wide DFS | `wideDfsConcatIterate` | `wideDfsUnfoldIterate` | 1 2 3 4 5 8 6 7 9 |
| wide DFS, reverse | `wideDfsConcatIterateRev` | `wideDfsUnfoldIterateRev` | 1 2 3 6 7 9 4 5 8 |
| BFS | `bfsConcatIterate` | `bfsUnfoldIterateMaybe` | 1 2 3 4 5 6 7 8 9 |
| BFS, reverse | `bfsConcatIterateRev` | `bfsUnfoldIterateRev` | 1 2 3 6 7 4 5 8 9 |
| post-order DFS | none | `unfoldTreeEvents_`, the `Leaf` and `Exit` events | 8 4 5 2 9 6 7 3 1 |

* DFS (depth first) outputs a node, then the subtrees of its children, one
  after another.
* Wide DFS outputs all the children of a node, then descends into the
  children one after another.
* BFS (breadth first) outputs the tree level by level.
* In wide DFS or in BFS level order the children of a node are saved before
  their turn comes for expansion.  The reverse versions expand
  (traverse) the pending nodes in the reverse of the order in which
  they were produced. The reverse version of BFS does not reverse each
  level, and is faster than the forward version on every benchmark tree
  except the 1000-ary tree in the unfold form, where the forward version
  takes 7 percent less time. In the concat form the two versions of wide
  DFS take times within 6 percent of each other; in the unfold form the
  forward version is faster on the 1000-ary tree and the combs, the reverse
  version on the binary tree, and on the lambda tree the two take the same
  time.
* Post-order DFS outputs a node after all its descendants. It is the order of
  GNU `find -depth`; see [A tree as a stream](#a-tree-as-a-stream).

```haskell docspec
>>> order t = Stream.toList $ t seed unf (Stream.fromPure 1)
>>> order Stream.wideDfsUnfoldIterate
[1,2,3,4,5,8,6,7,9]
>>> order Stream.wideDfsUnfoldIterateRev
[1,2,3,6,7,9,4,5,8]
>>> order Stream.bfsUnfoldIterateMaybe
[1,2,3,4,5,6,7,8,9]
>>> order Stream.bfsUnfoldIterateRev
[1,2,3,6,7,4,5,8,9]
```

### Memory and open streams

| Order | Streams open at a time | Memory |
|---|---|---|
| DFS | one for each node on the current path | the open streams |
| DFS with lookahead, `concatIterate_`, `unfoldIterateMaybe_` | one for each node on the current path that has siblings left | the open streams, each with the sibling generated ahead |
| wide DFS | one | the children not yet expanded of the nodes on the current path |
| BFS | one | the nodes of the next level that have children |

In a directory traversal an open stream is an open directory, and the number
of open directories is limited by the open file limit. DFS keeps a directory
open for each directory on the current path and can exceed the limit on a
deep tree. Wide DFS and BFS read each directory from start to end before they
open the next one.

### DFS on list like trees

`concatIterate_` and `unfoldIterateMaybe_` have the same signatures
as `concatIterate` and `unfoldIterateMaybe` and give the same output.
Before they descend into the children of a node, they step the stream of
the remaining siblings of the node once. If the stream has stopped, the node
is the last child of its parent and the stream is not stored; otherwise the
sibling generated ahead is stored with the rest of the stream. On a tree in
which every node is the last child of its parent, such as a linked list,
these variants use constant memory, while `concatIterate` and
`unfoldIterateMaybe` store a stream for each level: on a tree of 10^6 nodes
made of two paths from the root, the maximum residency is 0.2 MB with
`unfoldIterateMaybe_` and 12 MB with `unfoldIterateMaybe`. On a path in
which every node has leaf children after the child that continues the path,
the stream of the siblings has elements left at every level, so the
variants store as many streams as the plain versions, each with the sibling
generated ahead, and can be slower.

The order of the effects is different for these variants: the next
sibling of a node is generated before the children of the node, and if
the consumer stops the stream early, one node may have been generated
but not output.

### Choosing a traversal

When the output order does not matter, use wide DFS, `wideDfsUnfoldIterate` or
`wideDfsConcatIterate`. It stores only the pending children that have children,
keeps one stream open at a time, and on trees held in memory takes at most 1.40
times the time of the fastest traversal of the same form on any tree shape. DFS
is slow on deep trees and BFS on trees with many non-leaf nodes in a level,
because the garbage collector copies the streams and nodes that they store: on
a path with a leaf child at every node, `unfoldIterateMaybe` takes 21 times the
time of `wideDfsUnfoldIterate`.

When processing a node costs much more than the traversal, the choice of the
form and of the order does not change the total time much. For example, listing
a directory node in the file system takes time of the order of microseconds
(~10 us), compared to this the traversal cost per node is negligible, listing a
tree of 3906 directories and 19,530 files takes 40 to 44 ms with DFS, BFS and
wide DFS, in the concat and in the unfold form, about 10 µs (10,000 ns) per
directory.

The times of every combinator on trees of several shapes are in
[Tree Traversal Performance](tree-traversal-performance.md).

### Other traversal orders

StreamK allows more modular combinators, they take a function argument
that combines two streams, this combine function decides the order:

```
StreamK.concatIterateWith, StreamK.mergeIterateWith
    :: (StreamK m a -> StreamK m a -> StreamK m a)
    -> (a -> StreamK m a)
    -> StreamK m a
    -> StreamK m a
```

`concatIterateWith` combines the streams as `concatMapWith` does, and
`mergeIterateWith` combines them pairwise, as a balanced tree, as
`mergeMapWith` does. A leaf generates the empty stream.

The two combinators give different orders only for a node with three or
more children; for two streams `a` and `b` both give ``a `combine` b``. The
following tree has a root with four children, each with three children:

```haskell docspec
>>> :{
branches :: Int -> [Int]
branches n
    | n == 1 = [2, 3, 4, 5]
    | n <= 5 = [10 * n + 1, 10 * n + 2, 10 * n + 3]
    | otherwise = []
:}

>>> :{
orderK iter combine =
    Stream.toList
        $ StreamK.toStream
        $ iter combine (StreamK.fromList . branches) (StreamK.fromPure 1)
:}

>>> orderK StreamK.concatIterateWith StreamK.append
[1,2,21,22,23,3,31,32,33,4,41,42,43,5,51,52,53]
>>> orderK StreamK.concatIterateWith StreamK.interleave
[1,2,3,21,4,22,31,23,5,32,41,33,51,42,52,43,53]
>>> orderK StreamK.mergeIterateWith StreamK.interleave
[1,2,4,3,5,21,41,31,51,23,43,33,53,22,42,32,52]
```

Let `s2` to `s5` be the streams generated for the children 2 to 5 of the
root, each containing the node and its descendants. With `append`,
`concatIterateWith` combines them as ``s2 `append` (s3 `append` (s4 `append`
s5))``: all of `s2` is output before `s3`, all of `s3` before `s4`, and so
on. The output is in DFS order.

With `interleave`, `concatIterateWith` combines them as ``s2 `interleave`
(s3 `interleave` (s4 `interleave` s5))``: `s2` gets every second turn, `s3`
every fourth, `s4` and `s5` every eighth. Node 5 is the ninth element of
the output.

`mergeIterateWith` combines them as ``(s2 `interleave` s3) `interleave`
(s4 `interleave` s5)``: each stream gets every fourth turn. On this tree
the output is level by level, but the order within a level is not left to
right: 2, 4, 3, 5.

These combinators work on CPS streams and do not fuse, so they are slower
than the fixed order combinators.

## Controlling the traversal

* Prune a subtree: return `Nothing` for its root, or filter the children in
  the children function.
* Stop early: use `Stream.take` or `Stream.takeWhile` on the output. The
  traversal generates no more nodes after the consumer stops.
* Limit the depth, or use the path from the root: carry the depth or the path
  in the node.

Depth limited to 2, with the depth carried in the node:

```haskell docspec
>>> :{
seedDepth (n, d) =
    if d < 2 && not (null (children n)) then Just (n, d) else Nothing
:}

>>> depthChildren (n, d) = [(c, d + 1) | c <- children n]
>>> unfDepth = Unfold.lmap depthChildren Unfold.fromList
>>> :{
limited =
    Stream.unfoldIterateMaybe seedDepth unfDepth (Stream.fromPure (1, 0))
:}

>>> Stream.toList (fmap fst limited)
[1,2,4,5,3,6,7]
>>> Stream.toList (Stream.take 3 dfs)
[1,2,4]
```

## Graphs: keeping state during a traversal

A graph traversal is a tree traversal that does not visit a node twice. It
needs the set of visited nodes. The state can be kept in five places:

| State | Where | Combinators | Order |
|---|---|---|---|
| global, mutable | in the children function, e.g. `filterM` on an `IORef` or a bitmap | all, including concurrent | that of the combinator |
| global, pure | in a `StateT` under the stream, used by `filterM` in the children function | all serial | that of the combinator |
| global, pure | in the traversal loop | `concatIterateScan` | decided by the generator |
| per path | in the traversal | `StreamK.concatIterateScanWith` | decided by the combine function |
| per path | in the node, as `(state, node)` | all | that of the combinator |

**Global mutable state.** The visited check goes in the children function. On
this graph 1 and 2 point to each other, and 3 points back to 1:

```haskell docspec
>>> :{
adjacent :: Int -> [Int]
adjacent n =
    case n of
        1 -> [2, 3]
        2 -> [1, 3]
        3 -> [1]
        _ -> []
:}

>>> :{
reachable :: Int -> IO [Int]
reachable root = do
    ref <- newIORef (Set.singleton root)
    let visit x = atomicModifyIORef' ref $ \s ->
            if Set.member x s then (s, False) else (Set.insert x s, True)
        nextNode x = Just $ Stream.filterM visit (Stream.fromList (adjacent x))
    Stream.toList $ Stream.concatIterate nextNode (Stream.fromPure root)
:}

>>> reachable 1
[1,2,3]
```

The check runs when a child is pulled from the stream of its parent, so nodes
are marked in the order the traversal reaches them. `atomicModifyIORef'` is
thread safe, so the same function works with `parConcatIterate`. With the
unfold traversals the filter goes on the `Unfold`: `Unfold.filterM visit`.

A BFS with `bfsConcatIterate` over a graph of 10^6 nodes with 3 edges per
node:

| Visited set | Time per node |
|---|---|
| `IORef IntSet` | 1,420 ns |
| unboxed `MutArray Bool` bitmap, `modifyIndex` | 730 ns |

**Global pure state in `StateT`.** The stream runs in `State (Set Int)`, and
the visited check reads and updates the state of the monad:

```haskell docspec
>>> import Control.Monad.Trans.State.Strict (State, evalState, get, put)
>>> :{
visitS :: Int -> State (Set.Set Int) Bool
visitS x = do
    s <- get
    if Set.member x s
    then pure False
    else put (Set.insert x s) >> pure True
:}

>>> :{
reachableS :: Int -> [Int]
reachableS root =
    let nextNode x =
            Just $ Stream.filterM visitS (Stream.fromList (adjacent x))
        nodes = Stream.concatIterate nextNode (Stream.fromPure root)
     in evalState (Stream.toList nodes) (Set.singleton root)
:}

>>> reachableS 1
[1,2,3]
```

The state is pure and the result is pure, and the same `visitS` works with
every serial combinator, fused or not. It does not work with the concurrent
combinators: a concurrent stream runs its workers with a copy of the monad
state taken when the stream starts, and the updates made by a worker are not
seen by the other workers or by the caller.

**Global pure state: `concatIterateScan`.**

```
concatIterateScan :: Monad m
    => (b -> a -> m b)                   -- update the state with an output
    -> (b -> m (Maybe (b, Stream m a)))  -- next stream from the state
    -> b                                 -- initial state
    -> Stream m a
```

It generates a stream from the state, runs every element of the stream
through the scan function, and when the stream ends generates the next stream
from the final state. It stops when the generator returns `Nothing`. With the
visited set and the next level as the state, it gives a BFS with an immutable
`Set`. It runs one stream at a time.

**Per-path state: `StreamK.concatIterateScanWith`.**

```
concatIterateScanWith :: Monad m
    => (StreamK m a -> StreamK m a -> StreamK m a)
    -> (b -> a -> m (b, StreamK m a))
    -> m b
    -> StreamK m a
    -> StreamK m a
```

The function receives the state of the parent and a node, and returns the
state for the children of the node and the stream of the children. Siblings
start from the same state. With the ancestors of a node as the state, a node
is expanded only into children that are not on its path. A directory walker
that follows symbolic links needs this check: a directory that is its own
ancestor is a loop, but two links to the same directory are not. It does not
fuse; carrying the per-path state in the node works with every fused
combinator.

## Batching nodes for performance

A node of the traversal can be a batch of tree nodes. The cost per element of
the traversal, and of every later stage of the pipeline, is then paid once per
batch. With `readEitherByteChunks`, a `Left` is a batch of directories and a
`Right` is a buffer of the paths found, separated by newlines:

```
f :: Either [Path] (Array Word8)
  -> Maybe (Stream IO (Either [Path] (Array Word8)))
f = either (Just . Dir.readEitherByteChunks id) (const Nothing)
```

Listing the tree of 3906 directories and 19,530 files of the `FileSystem.DirIO`
benchmark, hot caches, with `concatIterate`:

| Element | Time | Allocation |
|---|---|---|
| one path (`readEitherPaths`) | 40.6 ms | 17 MB |
| batch of paths (`readEitherChunks`) | 35.0 ms | 6.7 MB |
| batch of directories, byte-array output (`readEitherByteChunks`) | 33.5 ms | 4.6 MB |

The traversal order then applies to batches:

* `readEitherChunks` outputs the subdirectories of a batch as new batches of 4
  and does not descend into them. BFS on these batches is BFS on directories,
  because a batch contains directories of one level only. DFS on batches is
  not DFS on directories.
* `readEitherByteChunks` traverses part of the tree itself. It adds the
  subdirectories it finds to its own list, fills a 32,000-byte output buffer,
  and when the buffer is full hands half of its pending directories back to
  the combinator. The order of the combinator then applies only to these
  batches, and DFS, BFS and wide DFS take about the same time. A consumer
  that needs a specific order, such as `cp -r`, needs one path or one
  directory per element.

## Concurrent traversal

`parConcatIterate` is the concurrent `concatIterate`. It takes a
configuration and the same children function as `concatIterate`, and expands
several nodes at the same time in worker threads; the output order is not
fixed. [Concurrent Tree Traversal](tree-traversal-concurrent.md) describes
the configuration and the output orders, and how batches of nodes and the
state of a traversal work with several workers.

## Folding a tree bottom up

`foldUnfoldTree` and `refoldUnfoldTree` generate a tree in the same way as
`unfoldIterateMaybe` and fold it bottom up, without building it: the result of
a node is computed from the node and the results of its children.
`foldUnfoldTree` recurses on the Haskell stack, `refoldUnfoldTree` keeps the
open nodes in a stack on the heap.

### Folding with a Fold

```
foldUnfoldTree :: Monad m =>
    (b -> Maybe a) -> Unfold m a b -> (b -> Fold m r r) -> b -> m r
foldUnfoldTreeWith :: Monad m =>
    (b -> Maybe a) -> Unfold m a b -> (b -> Stream m r -> m r) -> b -> m r
```

The function for a node of `foldUnfoldTree` returns a fold, which folds the
results of the children of the node to the result of the node:

```haskell docspec
>>> sumNode b = (b +) <$> Fold.sum
>>> Stream.foldUnfoldTree seed unf sumNode 1
45
```

`foldUnfoldTreeWith` passes the node and the stream of the results of its
children to the function for the node, so any stream operation can be used on
the children. `foldUnfoldTree f unf node` is
`foldUnfoldTreeWith f unf (Stream.fold . node)`:

```haskell docspec
>>> sumNodeWith b results = (b +) <$> Stream.fold Fold.sum results
>>> Stream.foldUnfoldTreeWith seed unf sumNodeWith 1
45
```

The result of a node can be the subtree of the node, which builds the tree in
memory. With the node function `\b -> Node b <$> Fold.toList`,
`foldUnfoldTree` returns the generated tree as a `Data.Tree`. To build a
forest from enter and exit events, `refoldTreeEvents` uses a `Refold` whose
state is the node and the list of its finished subtrees. The examples are in
[Data.Tree Equivalents](tree-traversal-data-tree.md), under unfoldTree and
unfoldForest.

The traversal of `foldUnfoldTree` and `foldUnfoldTreeWith` is depth first and
recursive: the whole subtree of a child is folded before the next child is
generated, and the recursion uses the Haskell stack in proportion to the depth
of the tree. The stream of the results of the children is fused with the fold
of the node. The remaining children of a node are not generated when its fold
returns `Done`, or when the node function of `foldUnfoldTreeWith` stops
consuming the stream.

### Folding with a Refold

```
refoldUnfoldTree :: Monad m =>
    (b -> Maybe a) -> Unfold m a b -> Refold m b r r -> b -> m r
```

`refoldUnfoldTree` takes a `Refold` for the nodes, and keeps the open nodes in
a stack on the heap instead of recursing on the Haskell stack. The inject
function of the `Refold` creates the state of a node from the node, step adds
the result of each child, and extract returns the result of the node.
`Refold.foldl' (+)` starts the state of a node with the node and adds the
result of each child:

```haskell docspec
>>> Stream.refoldUnfoldTree seed unf (Refold.foldl' (+)) 1
45
```

Use `refoldUnfoldTree` when the depth of the tree can exceed the stack limit,
or for wide trees. With the stack limited to 1 MB, `+RTS -K1M`, the
`foldUnfoldTree` benchmark on a path of 5 * 10^4 nodes with a leaf child at
every node, 10^5 nodes in all, fails with a stack overflow, and the
`refoldUnfoldTree` benchmark completes.

On trees held in memory, `refoldUnfoldTree` is the fastest of the three
bottom-up folds on a complete 1000-ary tree and on a path with 10 leaf children
at every node. `foldUnfoldTree` takes 0.35 to 0.55 times the time of
`refoldUnfoldTree` on a path with a leaf child at every node and on two paths
from the root: on these deep trees the frames of the `refoldUnfoldTree` stack
live long, and the garbage collector copies them. On a complete binary tree
`foldUnfoldTree` and `refoldUnfoldTree` take times within 1 percent of each
other. The times are in [Tree Traversal
Performance](tree-traversal-performance.md#bottom-up-folds).

### Example: du with foldUnfoldTreeWith

The total size of the files under each directory, printed after the totals of
its subdirectories, in the same format and order as `du -b`:

```
import Streamly.FileSystem.Path (Path)
import System.Directory (getFileSize)

import qualified Streamly.Data.Fold as Fold
import qualified Streamly.FileSystem.Path as Path
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.FileSystem.DirIO as Dir

du :: Path -> IO Integer
du root =
    Stream.foldUnfoldTreeWith
        (either Just (const Nothing))
        (Dir.eitherReaderPaths id)
        size
        (Left root)

    where

    size (Left dir) results = do
        total <- Stream.fold Fold.sum results
        putStrLn (show total ++ "\t" ++ Path.toString dir)
        return total
    size (Right file) _ = getFileSize (Path.toString file)
```

With the default read options of `Dir.eitherReaderPaths`, a symbolic link to a
directory is a `Right`, so it is not traversed. `getFileSize`, from the
`directory` package, follows symbolic links, so a link to a file is counted
with the size of the file, whereas `du` counts the size of the link.

A concurrent `du` is in
[Concurrent Tree Traversal](tree-traversal-concurrent.md).

### Reducing a stream as a balanced tree

`bfsReduceIterate` reduces a stream as a balanced tree: the elements of the
input stream are the leaves, and the tree is built bottom up into one value.
It combines the elements pairwise, collects the results as the next level,
and repeats until one value is left:

```haskell docspec
>>> Stream.bfsReduceIterate (\a b -> pure (a + b)) (Stream.fromList [1 .. 10])
Just 55
```

`StreamK.mergeMapWith` combines streams pairwise in the same way. A merge sort
has this shape:

```haskell docspec
>>> mergeSort = StreamK.mergeMapWith (StreamK.mergeBy compare) StreamK.fromPure
>>> input = StreamK.fromList [5, 1, 4, 2, 3]
>>> Stream.toList $ StreamK.toStream $ mergeSort input
[1,2,3,4,5]
```

## A tree as a stream

A tree is represented as a stream of `TreeEvent`s. A node with children is an
`Enter` event before the events of its children and an `Exit` event after
them. A node without children is a `Leaf` event.

```
data TreeEvent b = Enter b | Leaf b | Exit b
```

### Generating the events

```
Stream.unfoldTreeEvents_ :: Monad m =>
    (b -> Maybe a) -> Unfold m a b -> Stream m b -> Stream m (TreeEvent b)
```

`unfoldTreeEvents_` generates a tree in DFS order and outputs its events:

```haskell docspec
>>> events = Stream.unfoldTreeEvents_ seed unf (Stream.fromPure 1)
>>> Stream.fold (Fold.drainMapM print) events
Enter 1
Enter 2
Enter 4
Leaf 8
Exit 4
Leaf 5
Exit 2
Enter 3
Enter 6
Leaf 9
Exit 6
Leaf 7
Exit 3
Exit 1
```

`Exit` is used to process a node after its descendants, for example to
remove a directory after its contents. Like `unfoldIterateMaybe_`,
`unfoldTreeEvents_` generates the next sibling of a node before the children
of the node.

### Folding the events

`refoldTreeEvents` folds the events bottom up with a `Refold` for the nodes,
and `foldTreeEvents` with a `Fold` for the nodes. `foldTreeEvents` is slower;
use it when the fold of a node is available only as a `Fold`.

```
Fold.refoldTreeEvents :: Monad m =>
    Refold m b r r -> Fold m r c -> Fold m (TreeEvent b) c
Fold.foldTreeEvents :: Monad m =>
    (b -> Fold m r r) -> Fold m r c -> Fold m (TreeEvent b) c
```

`refoldTreeEvents node roots` uses the `Refold` `node` as `refoldUnfoldTree`
does: inject creates the state of a node on `Enter b`, step adds the result of
each child, and extract returns the result of the node on `Exit b`. A `Leaf b`
calls inject and then extract. If inject or step returns `Done`, the value in
`Done` is the result of the node, and the events of its remaining descendants
are skipped. The results of the roots are folded by `roots`; if `roots` returns
`Done`, the rest of the stream is not consumed. The fold keeps the state of
each open node, the ancestors of the current node, so its memory use is
proportional to the depth of the tree.

The sum of the nodes of each subtree, with `Refold.foldl' (+)`:

```haskell docspec
>>> sums = Fold.refoldTreeEvents (Refold.foldl' (+)) Fold.toList
>>> Stream.fold sums events
[45]
```

`foldTreeEvents` folds the results of the children of a node with a `Fold`;
it is slower than `refoldTreeEvents`, because `Fold.snoc` allocates a new
`Fold` for every child. The number of nodes of each subtree, collected for
the root:

```haskell docspec
>>> size = Fold.foldTreeEvents (\_ -> (+ 1) <$> Fold.sum) Fold.toList
>>> Stream.fold size events
[9]
```

Any stream combinator can be used between the traversal and the fold, for
example `Stream.take`, or a function that writes the events to a file and
another that reads them back. `foldUnfoldTree` and `foldUnfoldTreeWith` do
not allow this, but are faster: computing the sum of each subtree of the
benchmark trees of 10^5 nodes takes 1.8 to 5.9 times as long with the events
and `refoldTreeEvents` as with `foldUnfoldTree`.

### Incomplete and malformed events

If the fold ends while nodes are open, at the end of the stream or when a
combinator such as `Fold.take` ends it, the open nodes are ended as if their
`Exit` had been seen. A prefix of the events then gives the corresponding part
of the tree. The first six events, up to `Leaf 5`, describe the subtree of 2
with the children 4 and 5. The open nodes 2 and 1 are ended when the stream
ends, and the sum for 1 is 1 + 2 + 4 + 8 + 5:

```haskell docspec
>>> Stream.fold sums (Stream.take 6 events)
[20]
```

An `Exit` ends the innermost open node; its label is not checked against the
label of the `Enter`. The folds raise an exception on an `Exit` when there is
no open node. For events that `unfoldTreeEvents_` did not generate,
`Stream.validateTreeEvents` raises an exception on an `Exit` whose label
differs from the label of its `Enter`, on an `Exit` without an open node, and
at the end of the stream if a node is still open.

### Example: rm -r with unfoldTreeEvents_

Each file is removed on its `Leaf` event, and each directory on its `Exit`
event, after the contents of the directory. The first argument returns `Just`
for every directory, so an empty directory also gets an `Enter` and an `Exit`
event:

```
import Streamly.FileSystem.Path (Path)
import Streamly.Internal.Data.Stream (TreeEvent(..))
import System.Directory (removeDirectory, removeFile)

import qualified Streamly.Data.Fold as Fold
import qualified Streamly.FileSystem.Path as Path
import qualified Streamly.Internal.Data.Stream as Stream
import qualified Streamly.Internal.FileSystem.DirIO as Dir

rmr :: Path -> IO ()
rmr root =
    Stream.fold (Fold.drainMapM remove)
        $ Stream.unfoldTreeEvents_
            (either Just (const Nothing))
            (Dir.eitherReaderPaths id)
            (Stream.fromPure (Left root))

    where

    remove (Leaf (Right file)) = removeFile (Path.toString file)
    remove (Exit (Left dir)) = removeDirectory (Path.toString dir)
    remove _ = return ()
```

`removeFile` and `removeDirectory` are from the `directory` package. With the
default read options of `Dir.eitherReaderPaths`, a symbolic link to a
directory is a `Right`: the link is removed, and the directory it points to is
not traversed.

## Combinator summary

| Module | Use | Combinators |
|---|---|---|
| `Stream` | fixed orders | the concat and unfold combinators of the traversal orders table |
| `Stream` | global state | `concatIterateScan` |
| `Stream` | events | `unfoldTreeEvents_`, `validateTreeEvents` |
| `Stream` | bottom-up folds | `foldUnfoldTree`, `foldUnfoldTreeWith`, `refoldUnfoldTree`, `bfsReduceIterate` |
| `Fold` | folds of events | `refoldTreeEvents`, `foldTreeEvents` |
| `StreamK` | orders given by a combine function | `concatIterateWith`, `mergeIterateWith`, `concatIterateScanWith` |
| `Stream.Prelude` | concurrent | `parConcatIterate` |

The `Iterate` suffix means that the output of a step is fed back as its
input, as in the list function `iterate`. The prefix names the order: no
prefix for DFS, `bfs` for BFS and `wideDfs` for wide DFS. `Rev` means that the
pending nodes are expanded in reverse order, and `par` that the traversal is
concurrent. The `Maybe` in `unfoldIterateMaybe` and `bfsUnfoldIterateMaybe`
is there because the plain names are taken by deprecated versions that take
an `Unfold m a a` and no leaf marker.
