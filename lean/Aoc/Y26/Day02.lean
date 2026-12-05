import Aoc.Solution

/-!
# Day 02

https://adventofcode.com/2026/day/2
-/

namespace Aoc.Y26.Day02


structure Pointer where
  pos : Fin 6 := 0
  cnt : Nat   := 0

def colors : Vector Char 6 := #v['r', 'o', 'y', 'g', 'b', 'v']

def toPositions (input: String) : Array (Fin 6) :=
  input.trimAscii.chars
  |>.filterMap colors.finIdxOf?
  |>.toArray

def delta (curr next : Fin 6) : Nat :=
  (next - curr - 1).val + 1

/-- Part 1. -/
def part1 (input : String) : String :=
  toPositions input
  |>.foldl (λ acc next => ⟨ next, acc.cnt + delta acc.pos next ⟩) ({}: Pointer)
  |>.cnt |> toString

#guard part1 "obbvb" == "16"

structure State (k : Nat) extends Pointer where
  rem : Vector (Fin 6) k

def step {k : Nat} (s : State (k + 1)) : State k :=
  let idx := List.finRange (k + 1) |>.foldl 
    (λ best i => if delta s.pos s.rem[i] > delta s.pos s.rem[best] then i else best) 0
  { 
    pos := s.rem[idx],
    rem := s.rem.eraseIdx idx
    cnt := s.cnt + delta s.pos s.rem[idx]
  }

def Nat.descend
    {S : Nat → Type}
    (step : {k : Nat} → S (k + 1) → S k)
    : {n : Nat} → S n → S 0
  | 0,     x => x
  | _ + 1, x => Nat.descend step (step x)
    
/-- Part 2. -/
def part2 (input : String) : String := Id.run do
  let start : State _ := { rem := (toPositions input).toVector }
  toString (Nat.descend step start).cnt

#guard part2 "rybryb" == "32"
#guard part2 "vrvbvg" == "33"
#guard part2 "roygbvroygbvroygbv" == "103"

/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

/-! Compile-time checks: these run on every `lake build` and in the editor.

def example1 : String := ""
#guard part1 example1 == ""
-/

end Aoc.Y26.Day02
