# Advent of Code 2026 in Haskell

My solutions to the 2026 Advent of Code puzzles, written in Haskell. Each day is a standalone file.

**This project is unfinished and unpolished.** Some parts are missing or don't work yet, and the code is mostly as I left it after getting an answer. Expect rough edges, slow solutions and a few values hardcoded for my own input.



## Setup

You need GHC and cabal, which you can install with [GHCup](https://www.haskell.org/ghcup/). I use GHC 9.6.7.

From the project folder, install the dependencies:

```sh
cabal update
cabal install --lib --package-env . split containers megaparsec combinatorial
```

This creates a local GHC environment file, so `ghc` and `runghc` can find the packages.

## Running

Puzzle inputs are not included. Save your own as `inputs/day1.txt`, `inputs/day2.txt` and so on, then run a day from the project folder:

```sh
runghc day1.hs
```

