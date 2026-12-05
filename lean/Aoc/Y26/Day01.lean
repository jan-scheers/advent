import Aoc.Solution
import Std.Data.HashMap

/-!
# Day 01

https://adventofcode.com/2026/day/1
-/

def example1 : String := "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"

namespace Aoc.Y26.Day01

def toInts (input : String) : List Int :=
  input.trimAscii.split Char.isWhitespace
  |>.toList.map (·.toInt!)

abbrev Counter := Std.HashMap Int Int

def count : Counter -> Int -> Counter
  | acc, k  => acc.insert k (acc.getD k 0 + 1)

/-- Part 1. -/
def part1 (input : String) : String :=
  toInts input
  |>.foldl count {}
  |>.toArray.qsort (λ a b => a.snd > b.snd)
  |>.take 3
  |>.map Prod.fst
  |>.foldl (· * ·) 1
  |> toString

#guard part1 example1 == "186276"


/-- Part 2. -/
def part2 (input : String) : String :=
  toInts input
  |>.foldl count {}
  |>.toArray.qsort (λ a b => a.snd < b.snd)
  |>.take 3
  |>.map Prod.fst
  |>.foldl (· * ·) 1
  |> toString

#guard part2 example1 == "193050"

/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

end Aoc.Y26.Day01
