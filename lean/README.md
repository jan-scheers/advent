# Advent of Code in Lean 4

```sh
lake exe aoc new 2      # create Aoc/Y26/Day02.lean from the template and register it
lake exe aoc 2          # run both parts (input is downloaded once into inputs/, gitignored)
lake exe aoc 2 ex       # run on inputs/2026/02.ex.txt (paste the example there)
lake build              # compile; also runs every `#guard` check in the day files
lake lint               # Batteries linter (docstrings, simp lemmas, …)
```

The session cookie for downloads is read from `$AOC_SESSION` or `~/.config/aoc/session`.

Toolchain: `lean-toolchain` pins the Lean version; elan installs it automatically.
Upgrade by editing it and the `batteries` rev in `lakefile.toml`, then `lake update`.
