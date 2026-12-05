/-!
The text `lake exe aoc new <day>` writes into `Aoc/Y26/DayNN.lean`.
`DAY` is replaced by the zero-padded day number.
-/

namespace Aoc.Template

/-- Template for a new day's file. -/
def dayFile : String := "import Aoc.Solution

/-!
# Day DAY

https://adventofcode.com/2026/day/DAY_UNPADDED
-/

namespace Aoc.Y26.DayDAY

/-- Part 1. -/
def part1 (input : String) : String :=
  let _ := input
  \"todo\"

/-- Part 2. -/
def part2 (input : String) : String :=
  let _ := input
  \"todo\"

/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

/-! Compile-time checks: these run on every `lake build` and in the editor.

def example1 : String := \"\"
#guard part1 example1 == \"\"
-/

end Aoc.Y26.DayDAY
"

end Aoc.Template
