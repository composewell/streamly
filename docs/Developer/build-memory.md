# GHC Memory Used by the Build

## Heap limits

The packages have a `limit-build-mem` cabal flag that limits the heap of
GHC with `+RTS -M`. The `cabal.project*` files enable the flag, and the CI
jobs pass `--flag limit-build-mem`. The limits make a build fail when the
memory needed to compile the code grows, before the build exceeds the
memory of a CI machine or of a developer's machine. We try to keep the memory
required low so that we can build on low-end machines as well.

`streamly-core` and `streamly` compile with `-Rghc-timing`, so each GHC
process prints a line like the following when it ends:

```
<<ghc: 214050504080 bytes, 3440 GCs, 145815500/244290496 avg/max bytes
residency (51 samples), 517M in use, ...>>
```

The maximum residency, 244 MB here, is the maximum live heap. "In use" is
the heap that the RTS obtained from the operating system, which is close to
the heap size that `-M` limits.

## Why the heap grows during a build

`ghc --make` compiles all the modules of a component in one process, and
keeps the interfaces and other state of the modules it has compiled.
The live heap grows with the size of the interfaces of the modules
compiled before it, mostly their inlinable code

In the build of `streamly-core` at f09edd9ae with GHC 9.10.3:

* The live heap before a module starts ranges from 19 MB, for the first
  modules, to 216 MB, near the end of the build.
* While a module compiles, the live heap rises above its value at the start
  of the module by the memory required by that module. Bigger modules can be
  split to reduce this amount.

The RTS collects the old generation when it reaches twice the live data of
the previous major collection (`-F2`), and uses a copying collector for it.
Therefore the heap in use is about twice the maximum live heap: in the build
of `streamly-core` at 34735c00e with GHC 9.10.3, the maximum live heap is
244 MB and the heap in use is 517 MB.

## Guideline for the size of a module

A module must not add more than 75 MB to the live heap that GHC has when it
starts compiling the module. If a module adds more, split it.

The compilation of a module adds to the heap that the modules compiled
before it have accumulated. So a module that adds a lot near the end of
the build determines the peak of the whole build.

## Measuring the heap of each module

Run the `ghc --make` command of the component, as `cabal build -v2` prints
it, again with `-fforce-recomp -ddump-timings +RTS -l -hT -i0.1 -RTS`. The
eventlog then has a heap census every 0.1 s and a marker for each
compilation phase of each module. From these, take the live heap before a
module starts and the maximum live heap while it compiles. The difference
is the increase of the module, which is the value that the guideline
limits. We use a script to do this.

The census forces a major collection every 0.1 s, so the heap in use in
such a run is larger than in a normal build. Only the live heap figures are
comparable with a normal build.

## Trading build time for memory

These RTS options reduce the heap in use, and the build takes longer. The
table shows a full build of `streamly-core` at 34735c00e with GHC 9.10.3,
`cabal.project.Werror`, `-j1` and `-M500M`, on a 2-core x86_64 Linux
machine, with each option added to the `+RTS` options of GHC:

| RTS options | Maximum live heap | Heap in use | GC time | Build time |
|---|---|---|---|---|
| none | 244 MB | 517 MB | 68 s | 280 s |
| `-c` | 235 MB | 486 MB | 81 s | 285 s |
| `-F1.5` | 250 MB | 412 MB | 137 s | 333 s |
| `-c -F1.5` | 249 MB | 378 MB | 174 s | 381 s |

* `-F1.5` collects the old generation when it reaches 1.5 times the live
  data instead of twice. The heap in use is 105 MB smaller than with no
  option, and the build takes 19% longer.
* `-c` compacts the old generation in place instead of copying it. Alone, it
  reduces the heap in use by only 31 MB.
* With both options, the heap in use is 139 MB smaller than with no option,
  and the build takes 36% longer.

The heap accumulated by `ghc --make` is released when the process ends. In
an experiment on `streamly-core` at f09edd9ae with GHC 9.10.3, a build was
stopped after module 114 of 151 and started again; GHC read the interfaces
of the compiled modules from the `.hi` files. In the restarted process the
live heap before module 115 is 54 MB, against 195 MB in a full build, and
the peak live heap of the whole build is 214 MB instead of 237 MB. The peak
is then reached by a module before the restart point.

## Choosing a fix when a build goes over its limit

1. If a module adds more than 75 MB, split it.
2. Otherwise, the build has grown with the number of modules. Raise the
   `-M` limit if the CI machines and the developers' machines have the
   memory.
3. If the memory of the machines is the constraint, add `-F1.5`, or `-c
   -F1.5`, and accept the longer build.
