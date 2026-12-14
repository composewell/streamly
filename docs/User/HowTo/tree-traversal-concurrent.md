# Concurrent Tree Traversal

The concurrent versions of the tree traversal combinators described in
[Tree Traversal](tree-traversal.md). `parConcatIterate`, exported by
`Streamly.Data.Stream.Prelude`, is the concurrent `concatIterate`, and is the
only concurrent tree traversal combinator at present.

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
>>> import Data.List (sort)
>>> import Streamly.Data.Stream.Prelude (Stream)
>>> import qualified Streamly.Data.Stream.Prelude as Stream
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

>>> :{
next :: Int -> Maybe (Stream IO Int)
next n =
    case children n of
        [] -> Nothing
        xs -> Just (Stream.fromList xs)
:}
```

## parConcatIterate

```
parConcatIterate :: MonadAsync m
    => (Config -> Config)
    -> (a -> Maybe (Stream m a))
    -> Stream m a
    -> Stream m a
```

`parConcatIterate` is the concurrent `concatIterate`. Worker threads take
streams from a work queue; a worker takes the first element of a stream, puts
the rest of the stream back on the queue, and expands the element. The
configuration selects the queue and the output order:

* default: a LIFO queue; nodes are output as they are produced, in no fixed
  order.
* `interleaved True`: a FIFO queue; the streams are run round robin, and the
  output is in no fixed order.
* `ordered True`: a LIFO queue, with the output reordered by the order in
  which the workers take the streams from the queue. This is the DFS order
  only when the workers do not overlap, for example with `maxThreads 1`.
  When a worker takes the remaining siblings of a node while another worker
  is still expanding a deeper node, the subtree of the siblings is output
  first, so with several workers the output order is not fixed.
* `maxThreads n` and `maxBuffer n` limit the number of workers and of
  buffered results.

```haskell docspec
>>> root = Stream.fromPure 1
>>> sort <$> Stream.toList (Stream.parConcatIterate id next root)
[1,2,3,4,5,6,7,8,9]
```

## State shared by the workers

The workers run the children function concurrently. State that the children
function updates, such as the set of visited nodes of a graph, must be in a
mutable variable that is safe to update from several threads, for example an
`IORef` updated with `atomicModifyIORef'`. A `StateT` under the stream does
not work: a concurrent stream runs its workers with a copy of the monad state
taken when the stream starts, and the updates made by a worker are not seen
by the other workers or by the caller.

## Batches of nodes

A worker splits a stream at every element, and each split is an operation on
the queue that the workers share. When an element is a batch of tree nodes,
such as a batch of paths of `Dir.readEitherChunks`, a stream is split once
per batch.

Listing the tree of 3906 directories and 19,530 files of the
`FileSystem.DirIO` benchmark with hot caches, measured as described in
[Tree Traversal Performance](tree-traversal-performance.md):

| Element | serial `concatIterate` | `parConcatIterate id` | `interleaved True` | `ordered True` |
|---|---|---|---|---|
| one path | 40.6 ms | 84.0 ms | 127 ms | 68.0 ms |
| batch of paths | 35.0 ms | 58.0 ms | 65.3 ms | 42.2 ms |

With hot caches, reading a directory does not wait for the disk, so the listing
is CPU bound. The serial traversal is fused, and the concurrent traversal adds
a queue operation for every element. On this machine, with 2 virtual CPUs,
every concurrent configuration takes more time than the serial traversal.
Batches reduce the number of queue operations: `parConcatIterate id` takes 2.1
times the time of the serial traversal with one path per element, and 1.7 times
with batches of paths. Concurrency can reduce the time when reading a directory
waits, for example for a disk or a network file system; the benchmark does not
measure this case.

## Example: du

The total size of the files in the tree. A sum does not depend on the order
of its inputs, so the output of `parConcatIterate` can be summed directly.
The workers read the directories and the file sizes; `catRights` drops the
directories:

```
import Streamly.FileSystem.Path (Path)
import System.Directory (getFileSize)

import qualified Streamly.Data.Fold as Fold
import qualified Streamly.Data.Stream.Prelude as Stream
import qualified Streamly.FileSystem.Path as Path
import qualified Streamly.Internal.FileSystem.DirIO as Dir

du :: Path -> IO Integer
du root =
    Stream.fold Fold.sum
        $ Stream.catRights
        $ Stream.parConcatIterate id children
        $ Stream.fromPure (Left root)

    where

    children (Left dir) = Just $ Stream.mapM entry (Dir.readEitherPaths id dir)
    children (Right _) = Nothing

    entry (Left dir) = return (Left dir)
    entry (Right file) = Right <$> getFileSize (Path.toString file)
```
