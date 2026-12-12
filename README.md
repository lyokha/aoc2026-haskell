My solution for the [Advent of Code 2026](https://adventofcode.com/2026) puzzles
crafted with Haskell.

| Day | Part 1                    | Part 2                    |
|-----|---------------------------|---------------------------|
| 1   | <ul><li>- [x] </li></ul>    | <ul><li>- [x] </li></ul>    |
| 2   | <ul><li>- [x] </li></ul>    | <ul><li>- [x] </li></ul>    |
| 3   | <ul><li>- [x] </li></ul>    | <ul><li>- [x] </li></ul>    |
| 4   | <ul><li>- [x] </li></ul>    | <ul><li>- [x] </li></ul>    |
| 5   | <ul><li>- [x] </li></ul>    | <ul><li>- [x] </li></ul>    |
| 6   | <ul><li>- [x] </li></ul>    | <ul><li>- [x] </li></ul>    |
| 7   | <ul><li>- [x] </li></ul>    | <ul><li>- [ ] </li></ul>    |
| 8   | <ul><li>- [x] </li></ul>    | <ul><li>- [ ] </li></ul>    |
| 9   | <ul><li>- [ ] </li></ul>    | <ul><li>- [ ] </li></ul>    |
| 10  | <ul><li>- [ ] </li></ul>    | <ul><li>- [ ] </li></ul>    |
| 11  | <ul><li>- [x] </li></ul>    | <ul><li>- [ ] </li></ul>    |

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
$ hyperfine -n aoc2026 -w 2 -r 5 -N "$(cabal list-bin aoc2026) 1"
Benchmark 1: aoc2026
  Time (mean ± σ):      10.6 ms ±   0.7 ms    [User: 6.1 ms, System: 4.2 ms]
  Range (min … max):     9.7 ms …  11.5 ms    5 runs

$ hyperfine -n aoc2026 -w 2 -r 5 -N "$(cabal list-bin aoc2026) 2"
Benchmark 1: aoc2026
  Time (mean ± σ):       3.6 ms ±   0.2 ms    [User: 1.7 ms, System: 1.7 ms]
  Range (min … max):     3.3 ms …   3.9 ms    5 runs

$ hyperfine -n aoc2026 -w 2 -r 5 -N "$(cabal list-bin aoc2026) 3"
Benchmark 1: aoc2026
  Time (mean ± σ):      55.5 ms ±   1.9 ms    [User: 51.6 ms, System: 3.4 ms]
  Range (min … max):    53.8 ms …  57.9 ms    5 runs

$ hyperfine -n aoc2026 -w 2 -r 5 -N "$(cabal list-bin aoc2026) 4"
Benchmark 1: aoc2026
  Time (mean ± σ):      99.0 ms ±   2.1 ms    [User: 94.9 ms, System: 3.2 ms]
  Range (min … max):    95.6 ms … 101.4 ms    5 runs

$ hyperfine -n aoc2026 -w 2 -r 5 -N "$(cabal list-bin aoc2026) 5"
Benchmark 1: aoc2026
  Time (mean ± σ):      98.6 ms ±   4.1 ms    [User: 89.9 ms, System: 7.9 ms]
  Range (min … max):    91.5 ms … 102.0 ms    5 runs

$ hyperfine -n aoc2026 -w 2 -r 5 -N "$(cabal list-bin aoc2026) 6"
Benchmark 1: aoc2026
  Time (mean ± σ):      40.2 ms ±   1.1 ms    [User: 35.7 ms, System: 4.2 ms]
  Range (min … max):    38.7 ms …  41.9 ms    5 runs
```

