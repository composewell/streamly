# Benchmarking

## Build and run benchmarks directly

```
$ cabal run bench:Data.Stream  # run selected
$ cabal run bench:Data.Stream -- --help # help on arguments
$ cabal run bench:Data.Stream -- --stdev 100000 # specify arguments
$ cabal run bench:Data.Stream --flag fusion-plugin # with fusion-plugin

$ cabal build bench:Data.Stream # build selected
$ cabal build --enable-benchmarks streamly-benchmarks # build all
$ cabal build --enable-benchmarks all # build all, alternate method

$ cabal build --flag "-opt" ... # disable optimization, faster build
```

## Building and Running Benchmarks with bench-runner

`bench-runner` executable can be used to run benchmarks. Why use it?
* It runs one benchmark pre invocation of the benchmark executable, no
  GC interference, more reliable results
* It specifies limits on heap, stack memory to verify the usage.
* It exposes groups of benchmarks to run
* It shows a summary report of all benchmark results
* It shows comparisons of results with previous runs

IMPORTANT NOTE:  The first time you run this executable it may take a long
time because it has to build the `bench-report` executable which has a
lot of dependencies.

You can install it once in the root of the repository and use it multiple times.

If you're using nix, you can install bench-runner like so:
```
$ cd benchmark/bench-runner
$ nix develop -c 'cabal install bench-runner --installdir=../../bin  --overwrite-policy=always'
$ cd ../../
$ bin/bench-runner <bench-runner-args>
```

You can use `cabal.project.report` to install bench-runner like so:
```
$ cabal install bench-runner --project-file=cabal.project.report --installdir=bin/  --overwrite-policy=always
$ bin/bench-runner <bench-runner-args>
```

To run without installing:
```
$ cabal run bench-runner --project-file=cabal.project.report -- <bench-runner-args>
```

## bench-runner: Quick start

Assuming `bench-runner` is the executable. You can replace `./bench-runner` with
`cabal run bench-runner --project-file=cabal.project.report --`

Note, you need to pass two mandatory arguments to bench-runner,
`package-version` and `package-name`. For the streamly-benchmarks package, pass
these as below:

```
bin/bench-runner --package-version 0.0.0 --package-name streamly-benchmarks
```

Useful commands:

```
$ ./bench-runner --help
$ ./bench-runner --quick # run all the benchmark suites
$ ./bench-runner --targets help # Show available benchmark suites
$ ./bench-runner --targets serial_grp # Run all serial benchmark suites
$ ./bench-runner --targets "Prelude.Serial Data.Parser" # run selected suites
$ ./bench-runner --no-measure # don't run benchmarks just show previous results

# Run all O(1) space complexity benchmarks in `Data.Stream` suite
$ ./bench-runner --targets Data.Stream --prefix Data.Stream/o-1-space

# Run a specific benchmark in `Data.Stream` suite
$ ./bench-runner --targets Data.Stream --prefix Data.Stream/o-1-space.generation.unfoldr
```

Note: `bench-runner` enables fusion-plugin by default.

## Comparing results with baseline

```
# Checkout baseline commit
$ ./bench-runner --quick

# Checkout commit with new changes
$ ./bench-runner --quick --append

# To add another result to comparisons just repeat the above command on
# desired commit

# To display the current results without running the benchmarks.
# See "Reporting without measuring" for more info.
$ ./bench-runner --no-measure
```

## Comparing benchmark suites

First see the available benchmark suites:

```
$ ./bench-runner --targets help
```

You will see some benchmark suites end with `_cmp`, these are comparison
groups. If you run a comparison group benchmark, comparison of all the
benchmark suites in that group will be shown in the end. For example to compare
all array benchmark suites:

```
$ ./bench-runner --targets array_cmp
```

## Reporting without measuring

You can use the `--no-measure` option to report the already measured results in
the benchmarks results file. A results file may collect an arbitrary number of
results by running with `--append` multiple times. Each benchmark has its own
results file, for example the `Prelude.Serial` benchmark has the results file at
`charts/Prelude.Serial/results.csv`.

You can also manually edit the file to remove a set of results if you like or
to append results from previously saved results or from some other results
file. After editing you can run `bench-runner` with the `--no-measure` option to
see the reports corresponding to the results.

## Additional benchmark configuration

### Stream size

You can specify the stream size (default is 100000) to be used for
benchmarking:

```
$ cabal run bench:Data.Stream -- --stream-size 1000000
```

### External input file

In the `FileSystem.Handle` benchmark you can specify the input file as an
environment variable:

```
$ export Benchmark_FileSystem_Handle_InputFile=./gutenberg-500.txt
$ cabal run FileSystem.Handle -- FileSystem.Handle/o-1-space/reduce/read/S.splitOnSeq
```

The automatic tests do not test unicode input, this option is useful to specify
a unicode text file manually.

## Running benchmarks on valid UTF8 input

To run the unicode benchmarks on valid utf8 input, you can do the following,

```
$ Benchmark_FileSystem_Handle_InputFile=<valid-unicode-filepath> ./bench-runner --benchmarks Unicode.Stream --cabal-build-options "-f include-strict-utf8"
```

## Benchmarking notes

We run each benchmark in an isolated process to minimize interference
of benchmarks and to be able to control the RTS memory restrictions per
benchmark.

### Gotchas

The benchmark driver forces a GC before and after the measurement.
However, we have observed
that sometimes the GC stats may not be accurate when the number of iterations
in the measurement is small (e.g. 1 iteration).  In such cases usually the
number of GCs and GC times would also be 0.

## Naming benchmarks

The name of a benchmark and the name of the IO action that it runs are the
same, and they start with the name of the exported function that the
benchmark measures. The fusion-plugin reports the core size of each
annotated action in the core-size CSV file of its module, and
`bench-runner --core-sizes` compares these sizes between builds. So when
the action has the name of the benchmark, the timing and allocation results
of a benchmark can be matched with its core size.

The rules:

* Use the exact name of the function, not a paraphrase. For example, the
  benchmark of `Stream.reverseUnbox` is `reverseUnbox`.
* Append each variant after an underscore, starting with a capital letter:
  `<function>_<Variant>`, for example `enumerateFromTo_Double` or
  `groupsWhile_Eq16`. If there is only one benchmark of a function, use the
  plain name of the function.
* If the benchmarks of a function differ in more than one dimension, add one
  variant for each dimension, in the same order in all the benchmarks of the
  function: `<function>_<Dimension1>_<Dimension2>...`. For example,
  `filter_Even_x1` and `filter_Even_x4` give the predicate and the number of
  compositions, and `foldUnfoldTree_BinaryTree_Identity` gives the tree and
  the monad. With a part for each dimension, the name says which
  dimensions a benchmark shares with the others and in which it differs.
* Name the concrete type of the elements, `_Int`, `_Integer` or `_Double`,
  not a class such as `Integral`.
* Use `_xN` only for the number of times the function is composed or
  nested, for example `append_x4` or `concatMapM_x3`, never for a size.
* If the benchmark uses the function through an operator or a do block,
  name it after the instance method, followed by the class:
  `ap_ApplicativeInstance_x2` for `<*>`, `discardFst_ApplicativeInstance`
  for `*>`, `then_MonadInstance` for `>>`, `bind_MonadInstance` for `>>=`
  and `alt_AlternativeInstance` for `<|>`. A direct call of the function,
  for example `Parser.splitWith`, keeps the name of the function.
* If the name of the function ends with an underscore, a variant follows a
  second underscore, for example `mapM__Foldable` for `mapM_`.
* Put other details in a note in parentheses after the name, for example
  `"concatMap_FromList (unfoldr outer=Max/3 inner=3)"`. The note is part of
  the benchmark name, but not of the action name, so it also tells apart
  benchmarks that run one action with different arguments.
* Do not use `/` in a name. tasty-bench treats `/` as the separator of
  benchmark groups.

The benchmarks of all the modules of a suite are put in one group for each
space complexity, for example in `Data.Stream`. So a name must be unique in
the suite, not only in its module. Where `Stream` and `Unfold` have a
function with the same name, the `Unfold` benchmark takes an `_Unfold`
suffix, for example `cross_Bounded_Unfold`. To find duplicate names:

```
$ grep -rhoP 'bench(IO)?\s+"\K[^"]*' Streamly/Benchmark/Data/Stream/ | sort | uniq -d
```

A shared helper that is inlined into several actions, for example
`sumConcatMap3`, is not a benchmarked action and keeps its own name.

## Benchmark actions

A benchmark measures all the work that its action does. So the action
should do the work of the function under test, and as little other work as
possible. The examples below are benchmarks whose results changed when they
became separate `NOINLINE` actions.

* Build an input that is not under test outside the action, and pass it to
  the action as an argument. The input is then built once and shared by all
  the runs. For example, the `listEqBy` benchmark of `Data.Parser` passes
  the list to match to the action. When the action built `[1 .. value]`
  itself, the benchmark also measured the construction of the list in every
  run, and the copying of the list by the garbage collector, because the
  parser returns the list. It took ten times as long as with the shared
  list.
* Consume the result in the action. `nfIO` evaluates the value that the
  action returns, but it does so outside the action, where the evaluation
  cannot fuse with the code that produces the value. For example, the
  `toStream` action of `Data.Fold` evaluates the stream that the fold builds
  and returns `()`. When the action returned the stream, `nfIO` evaluated it
  through its step function, which is not known outside the action, and the
  benchmark allocated a `Yield` for each element.
* Pass a value that a program computes at run time as an argument of the
  action, not as a constant. GHC can use a constant to simplify the function
  under test. For example, the `takeEndBy_` benchmark of `CrossModule`
  filters out `'a'` before `takeEndBy_ (== c)`. When the action was inlined
  with `c = 'a'`, GHC knew that the predicate of `takeEndBy_` is always
  false, and removed it from the loop.
* Use the argument that `benchIO` passes to the action to build the input,
  for example as the start of the input stream. `benchIO` takes this value
  from `randomRIO (1, 1)` in every run, so that GHC cannot compute the result
  once, outside the loop that runs the benchmark.
* Check that a benchmark does the work. A benchmark that takes nanoseconds
  and allocates nothing, although its input has many elements, does not
  measure the function. For example, `eqArray` of `Data.RingArray` took
  0.62 ns and allocated nothing when it was inlined, which means that the
  comparison was not done in each run. As a `NOINLINE` action it takes
  about 70 μs.

### Fusion annotations on benchmark actions

Each benchmarked action is a `NOINLINE` binding with fusion-plugin
annotations, which list the types whose constructors the core of the action
is allowed to match and construct, and the type classes it is allowed to
use:

```
{-# ANN fromListM (PermitPatternMatches [''[]]) #-}
{-# ANN fromListM (PermitConstructions [''[],''Int]) #-}
{-# NOINLINE fromListM #-}
fromListM :: Int -> Int -> IO ()
```

Any of these annotations enables the check of the action for all three
kinds, the pattern matches, the constructions and the type classes. A kind
without an annotation is checked with an empty list, so the action above
does not use any type class. An action that does not permit anything has a
`CheckFusion` annotation, which enables the check without any list:

```
{-# ANN drain CheckFusion #-}
{-# NOINLINE drain #-}
drain :: Int -> Int -> IO ()
```

When the plugin reports a type for such an action, replace `CheckFusion` by
the list of the kind that reports the type.

The benchmarks use only `Permit...` lists, not `Forbid...` lists, because a
Permit list documents all the types that do not fuse in the action.

Only annotated bindings are checked and reported in the core-size CSV file.
With the `inspection` and `fusion-plugin` flags and GHC 9.14 the build fails
on a violation. The plugin reports a type that is used but not listed as "found
forbidden", and a listed type that is not used as "redundant (safe to
remove)". Update the lists in both directions. To add a new action, start
with `CheckFusion`, build with `--flag inspection`, and add the reported
types. Check whether each reported type is expected before you add it,
because a type added to the list hides a fusion regression from later
builds.

The plugin reports the types at the calls to a function separately, for
example "at the calls to GHC.Internal.Err.error: [GHC.Internal.Classes.IP]".
If a type is reported only at the calls to some functions, list the
functions in a `PermitCalls` annotation in place of the type, for example
`{-# ANN one (PermitCalls ['error]) #-}` in place of `''IP`. The annotation
permits the pattern matches and the constructions at the calls to the
functions only, so the plugin still reports the type in the rest of the
action. The report can show a name that GHC generates, such as
`hGetBufSome1` or `hPutBuf2`. List the function of the source,
`'hGetBufSome` or `'hPutBuf`, which the plugin matches with the generated
one. If the annotation cannot name the function, because its module does
not export it, keep the type in the list and name the function in a comment
above the annotation.

The core of an action depends on the GHC version, so the lists are kept in
sync with the GHC version of the `fusion-inspection` and PERF jobs of CI,
GHC 9.14.1. A build with another GHC version can report differences, so
with another version the plugin reports a violation as a warning and the
build does not fail.

## Diagnosing Performance Issues

### Reproducible comparison

When comparing different compilers we need to make sure that we are
using exactly the same versions of the libraries for apples to apples
comparison. We have seen cases where a change in the "random" library
caused allocations regressions in the new version of compiler because of
the way in which the benchmark code was generated due to the change.

When it is required to reproduce benchmark results precisely across
different systems, it is recommended that you create and use a cabal
freeze file so that the versions of all libraries are pinned.

### Identifying issues

There are two ways to find problematic code:

1. Run performance benchmarks using `bench-runner`, select the benchmarks
   that are taking more than expected time.
2. When making a new change, compare with the baseline and select benchmarks
   with the most regression reported by `bench-runner`.

Number of allocations are the most stable measure that do not vary from
run to run. `cpuTime` and `bytesCopied` may vary. When comparing two
runs for regression the first thing to look at is the difference in
allocations. Also note that allocations may vary from run to run for
concurrent benchmarks.

The next thing to look at is cpuTime. Please note that cpuTime may
fluctuate quite a bit, you may want to run the relevant benchmarks
without the --quick mode for confirming and make sure no other load is
running on the system when measuring.

Usually the increase is cpuTime is proportional to the increase in
allocations but sometimes it may increase independently because more cpu
instructions are being executed. TBD - we should count the instructions
instead.

### Inspection Testing

Before you proceed make sure have to run the benchmarks with
`inspection` flag on. It may catch any obvious issues or regressions.

```
$ cabal build --flag inspection --flag fusion-plugin --enable-benchmarks streamly-benchmarks
```

### Compiling with diagnostics

1. Comment out all other benchmarks in the given benchmark suite, and
   keep only the one you are examining.
2. Edit the file and add the following line on top:

```
{-# OPTIONS_GHC
  -ddump-simpl
  -ddump-to-file
  -dsuppress-all
  -Wmissed-specialisations
  -Wall-missed-specialisations
  -fplugin-opt=Fusion.Plugin:verbose=2
  -fplugin-opt=Fusion.Plugin:dump-core
#-}
```
3. Build the benchmark suite with fusion-plugin enabled:

```
$ cabal build bench:Prelude.Serial --flag fusion-plugin
```

See the `.dump-simpl` file in the cabal build directory. You can find it
like this:

```
$ find dist-newstyle/ -name "*.dump-simpl"
```

Make sure you are looking into the right build dir (`--build-dir` may change
`dist-newstyle` to something else), and check in the appropriate GHC
version dir.

### Compiling standalone example

Sometimes you may want to create a separate program from the benchmark code
removing the benchmarking harness to simplify and isolate the code for better
reasoning and simpler core.

Add the following GHC options at the top of your file, say, example.hs:

```
{-# OPTIONS_GHC
  -ddump-simpl
  -ddump-to-file
  -dsuppress-all
  -Wmissed-specialisations
  -Wall-missed-specialisations
  -fplugin Fusion.Plugin
  -fplugin-opt=Fusion.Plugin:verbose=2
  -fplugin-opt=Fusion.Plugin:dump-core
#-}
```

Do not include the optimization options in OPTIONS_GHC pragma, instead, specify
them on the command line. This is to avoid optimization failing if you import
another module which is not compiled with the same optimization options.

```
$ cabal build # build and write ghc environment file
$ ghc -O2 -fspec-constr-recursive=16 -fmax-worker-args=16 example.hs
```

To pinpoint where the optimization is going wrong you can examine the
plugin generated core files for each optimization pass. The files are
numbered for each optimization pass. You can compare successive files
using side-by-side diff and see what the compiler is doing between each
pass.

### Diagnosing the Problem

#### Specialization Issues

Look for missed specialization messages. When you are comparing against a
baseline, check if something that was specialized before is no longer
specialized.

In the core you have to look for type class dictionaries e.g.

```
exc_r6DD = \ @s_a6ai -> try $fMonadCatchIO $fExceptionSomeException
```

Search for `$f` in the core.

#### Fusion Issues

Look for unfused function warnings emitted by fusion-plugin. You may
want to take a look at the unfused constructors or functions that
fusion-plugin is warning about.  Beware that:

* fusion-plugin emits warnings for unfused stuff in intermediate functions as
  well, those should be ignored.
* the constructors may remain genuinely unfused unless the loop is
  closed. So you should look at the warnings in the file where the loop is
  closed and everything is supposed to be fused.

Also, look at the core for unfused constructors. At times you may need
to look for the boxed primitive type constructors e.g. W8# or I#, these
may not be eliminated, usually, due to strictness issues.

Often it is useful to diff and compare the core without the problem and
the core with the problem especially in cases when the problem is due to
GHC version changes, or smaller changes in the code.

Note, some operations are inherently fusion breaking, those cannot fuse,
they are usually annotated so in their documentation.

### Resolving the problem

Review the problematic code, see [the optimization
guide](/docs/Developer/optimization-guidelines.md) for common problems and how to
solve those. If no obvious issues are found on review, then generate and
examine the core.

You may want to add the `Fuse` annotation on some of those constructors
to make the code fuse. Please note that unnecessary `Fuse` annotations
may cause unnecessary inlining. Also, make sure that the constructor you
are adding fuse annotation is not shared by any other code where you may
not want inlining/fusion.
