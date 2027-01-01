# Tree Traversal Performance

The time and memory of the tree traversal combinators described in
[Tree Traversal](tree-traversal.md), measured on trees held in memory, where
generating and processing a node costs a few instructions. When processing a
node costs much more, as in a directory traversal, the choice of the
combinator changes the total time little.

## Benchmark trees

The benchmarks use trees of these shapes. The number of levels is for trees
of 10^6 nodes.

| Tree | Shape | Levels | Leaves / nodes |
|---|---|---|---|
| 1000-ary | complete 1000-ary tree | 3 | 999 / 1000 |
| binary | complete binary tree | 20 | 1 / 2 |
| comb-10 | each node has one non-leaf child, then 10 leaves | about 9 * 10^4 | 10 / 11 |
| comb | each node has one non-leaf child, then one leaf | about 5 * 10^5 | 1 / 2 |
| lambda | two straight paths from the root | about 5 * 10^5 | 2 / 10^6 |

## Leaf nodes

The seed function and the children function return `Nothing` for a leaf. The
traversal then does not create a stream for the leaf, and BFS does not store
the leaves.

The tables compare two seed functions on complete trees of 10^6 nodes:

* `Just`: the seed function returns `Just` for every node, and the unfold
  generates no children for a leaf.
* `Nothing`: the seed function returns `Nothing` for a leaf.

Time per node of `unfoldIterateMaybe` (depth first):

| Tree     | Leaves   | `Just`  | `Nothing` |
|----------|----------|---------|-----------|
| binary   | 1/2      | 7.1 ns  | 4.7 ns    |
| 1000-ary | 999/1000 | 7.1 ns  | 1.7 ns    |

Time per node and peak memory of `bfsUnfoldIterateMaybe` (breadth first):

| Tree     | Leaves   | `Just` time | `Just` memory | `Nothing` time | `Nothing` memory |
|----------|----------|-------------|---------------|----------------|------------------|
| binary   | 1/2      | 88 ns       | 57 MB         | 42 ns          | 32 MB            |
| 1000-ary | 999/1000 | 125 ns      | 129 MB        | 3.3 ns         | 6 MB             |

Breadth first gains more because with `Just` it stores every leaf until the
traversal reaches the leaf's level.

## Traversal orders

The traversals are run on trees of 10^6 nodes. The bytes allocated and the
bytes copied are measured in the same runs as the time.

### Time

Time per node in ns, the concat form:

| Function                  | 1000-ary | binary   | comb-10  | comb     | lambda   |
|---------------------------|----------|----------|----------|----------|----------|
| `concatIterate`           | **13.4** | 26.9     | 43.1     | 195.0    | 246.5    |
| `concatIterate_`          | 13.6     | **25.5** | 48.0     | 178.5    | **21.5** |
| `wideDfsConcatIterate`    | 13.8     | 28.0     | 17.5     | 24.6     | 23.8     |
| `wideDfsConcatIterateRev` | 13.5     | 26.2     | **17.4** | **24.1** | 24.4     |
| `bfsConcatIterate`        | 14.6     | 221.0    | 18.8     | 27.3     | 29.4     |
| `bfsConcatIterateRev`     | 14.0     | 193.5    | 18.1     | **24.1** | 24.6     |

The unfold form:

| Function                  | 1000-ary | binary   | comb-10  | comb     | lambda   |
|---------------------------|----------|----------|----------|----------|----------|
| `unfoldIterateMaybe`      | 1.69     | 4.74     | 6.33     | 72.70    | 33.50    |
| `unfoldIterateMaybe_`     | **1.67** | 4.79     | 14.85    | 75.80    | 3.21     |
| `wideDfsUnfoldIterate`    | 1.69     | 6.45     | **1.69** | **3.40** | 1.62     |
| `wideDfsUnfoldIterateRev` | 3.22     | **4.59** | 3.21     | 4.66     | **1.60** |
| `bfsUnfoldIterateMaybe`   | 3.29     | 41.75    | 3.90     | 7.56     | 8.54     |
| `bfsUnfoldIterateRev`     | 3.59     | 28.75    | 3.67     | 5.50     | 4.79     |

### Allocation

Bytes allocated per node, the concat form:

| Function                  | 1000-ary | binary   | comb-10  | comb     | lambda   |
|---------------------------|----------|----------|----------|----------|----------|
| `concatIterate`           | 96       | 180      | 111      | 180      | 193      |
| `concatIterate_`          | 96       | 174      | 113      | 192      | 144      |
| `wideDfsConcatIterate`    | 96       | 174      | 107      | 156      | 144      |
| `wideDfsConcatIterateRev` | 96       | 168      | 109      | 168      | 168      |
| `bfsConcatIterate`        | 96       | 180      | 111      | 180      | 192      |
| `bfsConcatIterateRev`     | 96       | 169      | 109      | 168      | 168      |

The unfold form:

| Function                  | 1000-ary | binary   | comb-10  | comb     | lambda   |
|---------------------------|----------|----------|----------|----------|----------|
| `unfoldIterateMaybe`      | 0.06     | 26       | 7.2      | 40       | 24       |
| `unfoldIterateMaybe_`     | 0.09     | 16       | 10.5     | 33       | 0        |
| `wideDfsUnfoldIterate`    | 0.10     | 42       | 0.0      | 0        | 0        |
| `wideDfsUnfoldIterateRev` | 0.07     | 26       | 6.5      | 20       | 0        |
| `bfsUnfoldIterateMaybe`   | 0.10     | 48       | 8.7      | 33       | 64       |
| `bfsUnfoldIterateRev`     | 0.07     | 36       | 6.5      | 20       | 20       |

The allocation per node shows how much of the traversal is not fused. In the
concat form the children streams are not fused with the traversal, and every
combinator allocates 96 to 193 bytes per node on every tree. In the unfold form
a leaf allocates nothing, and the allocation comes from the streams and nodes
that the traversal stores. When the traversal stores nothing, the traversal of
the whole tree of 10^6 nodes allocates a few hundred bytes: wide DFS on the
comb-10, comb and lambda trees, `wideDfsUnfoldIterateRev` and
`unfoldIterateMaybe_` on the lambda tree.

### Bytes copied by the garbage collector

Bytes copied by the garbage collector per node, the concat form:

| Function                  | 1000-ary | binary   | comb-10  | comb     | lambda   |
|---------------------------|----------|----------|----------|----------|----------|
| `concatIterate`           | 0.01     | 0        | 39       | 232      | 292      |
| `concatIterate_`          | 0.01     | 0        | 44       | 230      | 0        |
| `wideDfsConcatIterate`    | 0.35     | 0        | 0        | 0        | 0        |
| `wideDfsConcatIterateRev` | 0.35     | 0        | 0        | 0        | 0        |
| `bfsConcatIterate`        | 0.34     | 233      | 0        | 0        | 0        |
| `bfsConcatIterateRev`     | 0.35     | 196      | 0        | 0        | 0        |

The unfold form:

| Function                  | 1000-ary | binary   | comb-10  | comb     | lambda   |
|---------------------------|----------|----------|----------|----------|----------|
| `unfoldIterateMaybe`      | 0.00     | 0        | 6.3      | 91       | 33       |
| `unfoldIterateMaybe_`     | 0.00     | 0        | 14.2     | 83       | 0        |
| `wideDfsUnfoldIterate`    | 0.00     | 0        | 0.0      | 0        | 0        |
| `wideDfsUnfoldIterateRev` | 0.00     | 0        | 0.0      | 0        | 0        |
| `bfsUnfoldIterateMaybe`   | 0.00     | 49       | 0.0      | 0        | 0        |
| `bfsUnfoldIterateRev`     | 0.00     | 33       | 0.0      | 0        | 0        |

A traversal takes more time the more it stores, because the garbage collector
copies the stored nodes and streams while they are live. When a traversal
copies more than 10 bytes per node, its time per node is greater than that of
the fastest traversal of the same form on the same tree by 0.7 to 1.0 ns per
byte copied: on the comb, `unfoldIterateMaybe` copies 91 bytes per node and
takes 69 ns per node more than `wideDfsUnfoldIterate`.

### Concat form or unfold form

The unfold form is faster. The `Unfold` is a static (known at compile time)
argument, so its step function is inlined into the traversal loop. The children
streams of the concat form are created at run time, and their step functions
are unknown at compile time, so the concat form is not fused with the
traversal loop. Time per node in ns of the fastest traversal of each form,
and the ratio of the two:

| Form   | 1000-ary | binary | comb-10 | comb | lambda |
|--------|----------|--------|---------|------|--------|
| concat | 13.4     | 25.5   | 17.4    | 24.1 | 21.5   |
| unfold | 1.67     | 4.59   | 1.69    | 3.40 | 1.60   |
| ratio  | 8.0      | 5.6    | 10.3    | 7.1  | 13.4   |

Use the unfold form with an `Unfold` that generates the children directly; an
`Unfold.fromStream` seed has the cost of the concat form.

`StreamK.concatIterateWith` and `StreamK.mergeIterateWith` take the
concat form: the iteration function returns a `StreamK` of the
children of a node. With `Stream`, the concat form is slower than
the unfold form because the children streams are not fused with the
traversal. A `StreamK` traversal is not fused in any case, so the concat
form does not make it slower.

### Choosing a traversal order

Time per node in ns of the fastest combinator of each order, all in the
unfold form.
<!--
DFS is the faster of `unfoldIterateMaybe` and
`unfoldIterateMaybe_`, wide DFS of `wideDfsUnfoldIterate` and
`wideDfsUnfoldIterateRev`, BFS of `bfsUnfoldIterateMaybe` and
`bfsUnfoldIterateRev`:
-->

| Order    | 1000-ary | binary   | comb-10  | comb     | lambda   |
|----------|----------|----------|----------|----------|----------|
| DFS      | **1.67** | **4.74** | 6.33     | 72.70    | 3.21     |
| Wide DFS | **1.69** | **4.59** | **1.69** | **3.40** | **1.60** |
| BFS      | 3.29     | 28.75    | 3.67     | 5.50     | 4.79     |

DFS stores a stream for each level of the current path, so it is slow
on deep trees such as the comb and the lambda tree.  DFS variants
`concatIterate_` and `unfoldIterateMaybe_`, store a stream only when
there is a fork in the tree, lambda tree is the extreme case with two
straight branches and only one fork.

BFS stores the non-leaf nodes of an entire level, so it is slow when a
level has many of them, as in the binary tree.

Wide DFS keeps one stream open at a time and stores only the pending
non-leaf children of the nodes on the current path.  On straight
branches it does not store anything, so it is fast on comb and lambda
trees as well where DFS is not as fast.  This makes it fast on all
shapes, the worst case is the binary tree.  When the output order does
not matter, wide DFS is the best choice for any tree shape.

## Values used at every node

The leaf test and the children function run at every node. A value that
they use from an enclosing scope, such as an `Int` argument of the function
that runs the traversal, is boxed. GHC unboxes it either once, before the
traversal loop, or at every use inside the loop. Which of the two GHC does
depends on how it arranges the loop, so a change elsewhere in the code can
switch between them. To unbox a value inside the loop, the compiled code
saves the live variables of the loop to the stack, tests whether the value
is evaluated, and loads the variables back; it does this even when the value
is already evaluated.

Bind such a value strictly in the function that runs the traversal, with a
bang pattern on the argument or a strict `let`. GHC then unboxes it once,
before the loop:

```hs
traverseUpTo !maxNode =
    Stream.fold Fold.sum
        $ Stream.unfoldIterateMaybe_ seed children (Stream.fromPure 0)

    where

    seed n = if 1000 * n + 1000 <= maxNode then Just n else Nothing
```

On a complete 1000-ary tree of 10^6 nodes, with `children n` the numbers
`1000 * n + 1` to `1000 * n + 1000`, this traversal takes 3.00 ns per node
without the bang and 1.62 ns with it.

A children stream in the concat form is a closure that uses the values it
was built from at every step. Match a pair from which a stream is built
strictly; a lazy pair is a thunk that the stream evaluates at every step:

```hs
children n
    | hasChildren n =
        case range n of
            (!from, !to) -> Just (Stream.enumerateFromTo from to)
    | otherwise = Nothing
```

## Bottom-up folds

Computing the sum of each subtree of trees of 10^5 nodes, with
`Refold.foldl' (+)` for `refoldUnfoldTree`, `\b -> (b +) <$> Fold.sum` for
`foldUnfoldTree`, and `\b s -> (b +) <$> Stream.fold Fold.sum s` for
`foldUnfoldTreeWith`:

Time per node in ns:

| Function                                   | 1000-ary | binary   | comb-10  | comb     | lambda   |
|--------------------------------------------|----------|----------|----------|----------|----------|
| `foldUnfoldTreeWith`                       | 3.70     | 5.06     | 4.79     | **9.80** | 19.40    |
| `foldUnfoldTree`                           | 3.65     | **4.55** | 4.80     | 9.83     | **9.29** |
| `refoldUnfoldTree`                         | **0.98** | 4.59     | **2.46** | 28.30    | 16.95    |
| `unfoldTreeEvents_` and `refoldTreeEvents` | 6.62     | 10.95    | 12.95    | 63.00    | 49.90    |

Bytes allocated per node:

| Function                                   | 1000-ary | binary | comb-10 | comb | lambda |
|--------------------------------------------|----------|--------|---------|------|--------|
| `foldUnfoldTreeWith`                       | 16       | 16     | 21      | 45   | 126    |
| `foldUnfoldTree`                           | 16       | 16     | 21      | 45   | 33     |
| `refoldUnfoldTree`                         | < 1      | 38     | 9       | 52   | 48     |
| `unfoldTreeEvents_` and `refoldTreeEvents` | 40       | 80     | 56      | 96   | 115    |

On a deep tree the recursive folds, `foldUnfoldTree` and
`foldUnfoldTreeWith`, use the Haskell stack in proportion to the depth;
`refoldUnfoldTree` keeps its stack on the heap.

On the lambda tree and the comb, `refoldUnfoldTree` takes longer than
`foldUnfoldTree`, because the garbage collector copies the frames of its
stack, which live long. comb-10 has 5.5 times fewer levels than the comb,
and there `refoldUnfoldTree` is the fastest. On the lambda tree,
`foldUnfoldTreeWith` allocates more than `foldUnfoldTree` because of the
code that GHC generates for the children function of that tree, not because
of the combinator. `unfoldTreeEvents_` and `refoldTreeEvents` are described
in [A tree as a stream](tree-traversal.md#a-tree-as-a-stream).

## Measurement setup

The numbers for trees held in memory are produced by the `Data.Stream`
benchmark of the `streamly-benchmarks` package, in the `benchmark` directory of
the streamly repository. The benchmarks are named
`<combinator>_<tree>`, for example `bfsUnfoldIterateMaybe_BinaryTree`, where
the tree is `Kary1000Tree`, `BinaryTree`, `Comb10Tree`, `CombTree` or
`LambdaTree`; a second underscore follows a combinator name that ends with an
underscore, as in `unfoldIterateMaybe__CombTree`. These give the traversal
orders and the bottom-up folds. The names with `_Identity` run the
traversals in the Identity monad, and `_Identity_FromList` generates the
children with `Unfold.fromList`. The leaf nodes, the values used at every
node and the visited set of a graph are given by the benchmarks whose names
end with `_JustLeaves`, `_LazyBound` and `_StrictBound`, and by the
`bfsConcatIterate_Graph_` benchmarks. The traversals are run on 10^6 nodes
and the folds, `foldUnfoldTree`, `foldUnfoldTreeWith`, `refoldUnfoldTree` and
`unfoldTreeEvents_`, on 10^5 nodes:

```
cabal run --enable-benchmarks streamly-benchmarks:bench:Data.Stream -- \
    --stream-size 1000000 -p '/Tree/ || /Graph/' +RTS -T -RTS
```

The directory listings are produced by the `FileSystem.DirIO` benchmark, which
lists a generated tree of 3906 directories and 19,530 files:

```
cabal run --enable-benchmarks streamly-benchmarks:bench:FileSystem.DirIO -- \
    +RTS -T -RTS
```

Each benchmark is run in a separate process, twice, or six times when the two
runs differ by more than 5 percent; the tables give the median. The time per
node is the time of a run divided by the number of nodes. tasty-bench reports
the allocated bytes, the bytes copied by the garbage collector and the peak
memory in units of 1024 and 1024^2 bytes, written KB and MB; the bytes per node
are computed from these.

The benchmarks are run on an AWS Lightsail instance, a KVM virtual machine with
2 virtual CPUs of an Intel Xeon Platinum 8259CL (Cascade Lake, 2.5 GHz), which
the guest reports as two hardware threads of one core, and 3.8 GB of RAM,
running Linux 6.12. They are compiled with GHC 9.10.3, `-O2` and the fusion
plugin. This processor has the jump conditional code (JCC) erratum: without
padding, the time of a loop changes by up to 2.5 times between builds,
depending on where the code of the loop is placed. The benchmarks are therefore
compiled with `-opta-Wa,-mbranches-within-32B-boundaries`, which pads the code
so that no jump crosses or ends on a 32-byte boundary. Even with the padding,
the times of some benchmarks differ by up to 18 percent between two builds that
differ only in an added benchmark module. The directory listings are measured
with hot caches.
