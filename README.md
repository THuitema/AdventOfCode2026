# Advent of Code in Haskell

This project uses Stack and the Haskell `base` and `containers` packages. Each puzzle lives in
`src/YearYYYY/DayDD.hs`; `app/Main.hs` selects the requested solution.

## Start a puzzle

1. Save your puzzle input as `inputs/2026/day01.txt` (the `inputs/` directory is ignored by Git).
2. Implement `solve` in `src/Year2026/Day01.hs`. Return `Right (part1, part2)` when both answers are ready.
3. Run it:

   ```sh
   stack run -- 2026 1
   ```

Pass a different input file as the third argument, for example:

```sh
stack run -- 2026 1 examples/day01.txt
```

To add another day, copy the Day 1 module, update its module name, add it to
`other-modules` in `advent-of-code.cabal`, and register it in `solution` in
`app/Main.hs`.

Build with `stack build`. Stack will install the pinned GHC version if needed.
