# Advent of Code 2026

## Setup

```bash
# Install Haskell if you have not already
curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
cabal update
```

## Usage

```bash
cabal run aoc -- 1              # check examples, then solve input/day01.txt
cabal run aoc -- 1 other.txt    # solve another input file
cabal test                      # check all examples
cabal test --test-options=2     # check examples of day 2 only
```

Solve in `src/DayNN.hs` (`part1`, `part2`: any `Show` result).
Put your puzzle input in `input/dayNN.txt` (gitignored).

## Examples

`examples/dayNN.txt`, or `dayNN-a.txt`, `dayNN-b.txt`, … for more than one:

```
part1: 11
part2: 31
---
<example input>
```

Leave out a `partN:` line to skip that part. Text answers go without quotes.
