# Data.Tree Equivalents

The streamly versions of the functions of `Data.Tree` in the containers
package, using the combinators described in
[Tree Traversal](tree-traversal.md).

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

`dfs` is its DFS traversal with `unfoldIterateMaybe`, `events` its enter,
leaf and exit events, and `toForest` the fold that builds a `Data.Tree`
forest from the events:

```haskell docspec
>>> import Data.List.NonEmpty (NonEmpty(..))
>>> import Data.Tree (Tree(..))
>>> import Streamly.Internal.Data.Stream (TreeEvent(..))
>>> import qualified Data.List.NonEmpty as NonEmpty
>>> import qualified Data.Tree as Tree
>>> import qualified Streamly.Internal.Data.Fold as Fold
>>> import qualified Streamly.Internal.Data.Refold.Type as Refold
>>> import qualified Streamly.Internal.Data.Stream as Stream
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

>>> seed n = if null (children n) then Nothing else Just n
>>> unf = Unfold.lmap children Unfold.fromList
>>> dfs = Stream.unfoldIterateMaybe seed unf (Stream.fromPure 1)
>>> events = Stream.unfoldTreeEvents_ seed unf (Stream.fromPure 1)
>>> :{
toForest =
    Fold.refoldTreeEvents (Refold.Refold step inject extract) Fold.toList

    where

    inject b = pure (Fold.Partial (b, []))
    step (b, ts) t = pure (Fold.Partial (b, t : ts))
    extract (b, ts) = pure (Node b (reverse ts))
:}
```

## Elimination and construction


The elimination functions of `Data.Tree` in the containers package consume a
tree built in memory. The streamly versions run on the generator, the seed
function and the `Unfold`, and the tree is not built.

| containers | streamly |
|---|---|
| `flatten`, `toList` (pre-order) | `unfoldIterateMaybe` |
| `Foldable` methods: `sum`, `elem`, `length` | `Stream.fold Fold.sum` etc. on the DFS output |
| `PostOrder` | the `Leaf` and `Exit` events of `unfoldTreeEvents_` |
| `leaves` | the `Leaf` events of `unfoldTreeEvents_` |
| `levels` | `bfsUnfoldIterateMaybe` with the depth in the node, grouped by depth |
| `edges` | the parent carried in the node |
| `pathsToRoot` | the path carried in the node |
| `pathsFromRoot` | the path carried in the node, reversed |
| `foldTree` | `foldUnfoldTree`, or the events and `refoldTreeEvents` |
| `drawTree` | `foldUnfoldTree`, holding the lines of each subtree |

The construction functions of `Data.Tree` take `f :: b -> (a, [b])`, which
returns the label of a node and the seeds of its children. In streamly the
element is both the label and the seed, and the seed function and the
`Unfold` give the children. The `Unfold` is monadic, so the `M` functions
correspond to the same combinators:

| containers | streamly |
|---|---|
| `unfoldTree`, `unfoldTreeM` | nodes: `unfoldIterateMaybe` on one root; tree: `foldUnfoldTree` building a `Node` |
| `unfoldForest`, `unfoldForestM` | nodes: `unfoldIterateMaybe` on a stream of roots; forest: `unfoldTreeEvents_` and `refoldTreeEvents` |
| `unfoldTreeM_BF`, `unfoldForestM_BF` | nodes: `bfsUnfoldIterateMaybe`, with the effects in BFS order; no combinator builds the tree from them |

To use a label different from the seed, generate `(label, seed)` pairs and
use `fmap fst` on the output.

The examples below compare the results with those of containers (use
containers 0.8 for newer functions):

```haskell docspec
>>> tree = Tree.unfoldTree (\n -> (n, children n)) 1
```

**flatten and Foldable.** The DFS output is the pre-order. `Fold.elem` stops
the fold, and the traversal, when it finds the element:

```haskell docspec
>>> Stream.toList dfs
[1,2,4,8,5,3,6,9,7]
>>> Tree.flatten tree
[1,2,4,8,5,3,6,9,7]
>>> Stream.fold Fold.sum dfs
45
>>> Stream.fold (Fold.elem 4) dfs
True
```

**PostOrder and leaves.** Select events from `unfoldTreeEvents_`:

```haskell docspec
>>> :{
postOrder (Enter _) = Nothing
postOrder (Leaf x) = Just x
postOrder (Exit x) = Just x
:}

>>> Stream.toList $ Stream.mapMaybe postOrder events
[8,4,5,2,9,6,7,3,1]

>>> :{
leaf (Leaf x) = Just x
leaf _ = Nothing
:}

>>> Stream.toList $ Stream.mapMaybe leaf events
[8,5,9,7]
```

**levels.** BFS outputs the nodes level by level. To find where a level
ends, carry the depth in the node:

```haskell docspec
>>> seedDepth' (n, d) = if null (children n) then Nothing else Just (n, d)
>>> depthChildren (n, d) = [(c, d + 1) | c <- children n]
>>> unfDepth = Unfold.lmap depthChildren Unfold.fromList
>>> :{
withDepth =
    Stream.bfsUnfoldIterateMaybe seedDepth' unfDepth (Stream.fromPure (1, 0))
:}

>>> sameLevel (_, d1) (_, d2) = d1 == d2
>>> byLevel = Stream.groupsWhile sameLevel (Fold.lmap fst Fold.toList)
>>> Stream.toList (byLevel withDepth)
[[1],[2,3],[4,5,6,7],[8,9]]
>>> Tree.levels tree
[[1],[2,3],[4,5,6,7],[8,9]]
```

**edges.** Carry the parent in the node; the root has none:

```haskell docspec
>>> seedEdge (_, n) = if null (children n) then Nothing else Just n
>>> edgeChildren n = [(Just n, c) | c <- children n]
>>> unfEdge = Unfold.lmap edgeChildren Unfold.fromList
>>> :{
withParent =
    Stream.unfoldIterateMaybe seedEdge unfEdge (Stream.fromPure (Nothing, 1))
:}

>>> edge (p, n) = fmap (\x -> (x, n)) p
>>> Stream.toList $ Stream.mapMaybe edge withParent
[(1,2),(2,4),(4,8),(2,5),(1,3),(3,6),(6,9),(3,7)]
```

**pathsToRoot and pathsFromRoot.** Carry the path to the root in the node. A
child adds itself to the path of its parent, so all the paths share their
tails and each node costs O(1). The paths of the subtree of 3:

```haskell docspec
>>> seedPath p = if null (children (NonEmpty.head p)) then Nothing else Just p
>>> pathChildren p = [NonEmpty.cons c p | c <- children (NonEmpty.head p)]
>>> unfPath = Unfold.lmap pathChildren Unfold.fromList
>>> :{
paths =
    Stream.unfoldIterateMaybe seedPath unfPath (Stream.fromPure (3 :| []))
:}

>>> Stream.toList paths
[3 :| [],6 :| [3],9 :| [6,3],7 :| [3]]
>>> Stream.toList $ fmap NonEmpty.reverse paths
[3 :| [],3 :| [6],3 :| [6,9],3 :| [7]]
```

The containers functions return a `Tree (NonEmpty a)`. To get the tree,
traverse the path-carrying generator with `unfoldTreeEvents_` and fold the
events with `toForest`.

**foldTree.** The examples of the containers documentation, with
`foldUnfoldTree`. The node function returns a fold of the results of the
children instead of receiving them as a list:

```haskell docspec
>>> foldTree node = Stream.foldUnfoldTree seed unf node 1
>>> foldTree (\x -> Fold.foldl' max x)
9
>>> leafCount n = if n == 0 then 1 else n
>>> foldTree (\_ -> leafCount <$> Fold.sum)
4
>>> foldTree (\_ -> maybe 0 (+ 1) <$> Fold.maximum)
3
>>> Tree.foldTree (\_ xs -> if null xs then 0 else 1 + maximum xs) tree
3
```

**drawTree.** The line of a node starts with `+- ` if the node has a next
sibling and with `` `- `` if it is the last child, and the lines of its
descendants depend on the same fact. No traversal output shows whether a node
is the last child, so the lines cannot be printed as the nodes are output.
`foldUnfoldTree` returns the lines of each subtree, and the node function
of the parent adds the prefixes:

```haskell docspec
>>> shift first other = zipWith (++) (first : repeat other)
>>> :{
drawSubtrees [] = []
drawSubtrees [t] = "|" : shift "`- " "   " t
drawSubtrees (t : ts) = "|" : shift "+- " "|  " t ++ drawSubtrees ts
:}

>>> draw b = (show b :) . drawSubtrees <$> Fold.toList
>>> drawing <- unlines <$> Stream.foldUnfoldTree seed unf draw 1
>>> drawing == Tree.drawTree (fmap show tree)
True
>>> putStr drawing
1
|
+- 2
|  |
|  +- 4
|  |  |
|  |  `- 8
|  |
|  `- 5
|
`- 3
   |
   +- 6
   |  |
   |  `- 9
   |
   `- 7
```

**unfoldTree and unfoldForest.** `foldUnfoldTree` builds the tree of one
root. The node function makes a `Node` from the element and the list of the
trees of its children:

```haskell docspec
>>> node b = Node b <$> Fold.toList
>>> built <- Stream.foldUnfoldTree seed unf node 1
>>> built == tree
True
```

`toForest` builds a forest from the events, one tree for each root in the
input stream:

```haskell docspec
>>> forest <- Stream.fold toForest events
>>> forest == [tree]
True
>>> roots = Stream.fromList [2, 3]
>>> forest2 <- Stream.fold toForest (Stream.unfoldTreeEvents_ seed unf roots)
>>> forest2 == Tree.unfoldForest (\n -> (n, children n)) [2, 3]
True
```

If the stream ends while nodes are open, `refoldTreeEvents` ends them as if
their `Exit` had been seen. The first six events, up to `Leaf 5`, give the
part of the tree that they describe; the open nodes 2 and 1 are ended when
the stream ends:

```haskell docspec
>>> prefix <- Stream.fold toForest (Stream.take 6 events)
>>> mapM_ (putStr . Tree.drawTree . fmap show) prefix
1
|
`- 2
   |
   +- 4
   |  |
   |  `- 8
   |
   `- 5
```

**A tree built in memory.** The combinators also traverse a `Data.Tree`: use
the tree as the seed, its subforest as the children, and `rootLabel` of the
output:

```haskell docspec
>>> seedTree t = if null (subForest t) then Nothing else Just (subForest t)
>>> fromTree = Stream.unfoldIterateMaybe seedTree Unfold.fromList
>>> Stream.toList $ fmap rootLabel $ fromTree (Stream.fromPure tree)
[1,2,4,8,5,3,6,9,7]
```
