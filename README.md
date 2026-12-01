My solution for the [Advent of Code 2026](https://adventofcode.com/2026) puzzles
crafted with Haskell.

| Day | Part 1                    | Part 2                    |
|-----|---------------------------|---------------------------|
| 1   | <ul><li>- [x] </li></ul>    | <ul><li>- [x] </li></ul>    |

Build with

```ShellSession
$ cabal build
```

Benchmarks were taken on my *Intel(R) Core(TM) i5-8250U CPU @ 1.60GHz* computer
with the original inputs appointed from the Advent of Code.

```ShellSession
$ ghc --version
The Glorious Glasgow Haskell Compilation System, version 9.12.4
```

```ShellSession
$ hyperfine -n aoc2026 -w 2 -r 5 "$(cabal list-bin aoc2026) 1"
Benchmark 1: aoc2026
  Time (mean ± σ):      10.4 ms ±   0.8 ms    [User: 5.9 ms, System: 4.3 ms]
  Range (min … max):     9.2 ms …  11.4 ms    5 runs
```

