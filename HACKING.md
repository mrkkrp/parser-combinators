# Hacking

* [Building and testing](#building-and-testing)
* [Benchmarks](#benchmarks)

This document tries to describe everything you need to know to
develop/maintain `parser-combinators`.

## Building and testing

The repository is a `cabal` project with a single package,
`parser-combinators`, which has a test suite and a benchmark. To build
everything and run the tests:

```console
$ cabal build all
$ cabal test all
```

## Benchmarks

The benchmarks are built with [Lynceus][lynceus] and measure both
allocations and the instructions retired in user space. Both metrics are
reproducible and much more reliable than measuring time. The current record
is kept in `bench/bench.record` and checked like a golden test. The whole
run takes about a second:

```console
$ cabal bench
```

The record is made with GHC 9.14.2, which CI checks it with, so the
benchmark must be built with that version, e.g. by passing `-w ghc-9.14.2`
to `cabal`.

A run fails where a benchmark allocates or retires 0.5% more or less than
the record says, or where all the benchmarks of a group together do 0.05%
more or less. If the change is intended, write the record again and review
the change to it like any other:

```console
$ LYNCEUS_ACCEPT=1 cabal bench
```

[lynceus]: https://github.com/mrkkrp/lynceus
