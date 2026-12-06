import Aoc.Solution

/-!
# Day 02

https://adventofcode.com/2026/day/2
-/

namespace Aoc.Y26.Day02


structure Pos where
  curr : Fin 6 := 0
  dist : Nat   := 0

def colors : Vector Char 6 := #v['r', 'o', 'y', 'g', 'b', 'v']

def toPositions (input: String) : Array (Fin 6) :=
  input.trimAscii.chars
  |>.filterMap colors.finIdxOf?
  |>.toArray

def Δ (curr next : Fin 6) : Nat :=
  let d := (next - curr).val
  if d == 0 then 6 else d

/-- Part 1. -/
def part1 (input : String) : String :=
  toPositions input
  |>.foldl (λ s next => ⟨ next, s.dist + Δ s.curr next ⟩) ({}: Pos)
  |>.dist |> toString

#guard part1 "obbvb" == "16"

structure Route (k : Nat) extends Pos where
  tail : Vector (Fin 6) k

def step {k : Nat} (s : Route (k + 1)) : Route k :=
  let furthest := List.finRange (k + 1) |>.foldl 
    (λ best i => if Δ s.curr s.tail[i] > Δ s.curr s.tail[best] then i else best) 0
  { 
    curr := s.tail[furthest],
    tail := s.tail.eraseIdx furthest
    dist := s.dist + Δ s.curr s.tail[furthest]
  }

def Nat.descend
    {S : Nat → Type}
    (step : {k : Nat} → S (k + 1) → S k)
    : {n : Nat} → S n → S 0
  | 0,     x => x
  | _ + 1, x => Nat.descend step (step x)
    
/-- Part 2. -/
def part2' (input : String) : String :=
  let start : Route _ := { tail := (toPositions input).toVector }
  toString (Nat.descend step start).dist

def count (input : String) : Vector Nat 6 :=
  (toPositions input).foldl
    (λ v (x : Fin 6) => v.set x (v[x] + 1))
    #v[0, 0, 0, 0, 0, 0]

def part2 (input : String) : String := Id.run do
  let counts := count input
  List.finRange 6 |>.map (λ i => -i)
  |>.foldl
    (λ (p : Pos) i => 
      if counts[i] > 0
        then ⟨i, p.dist + 6 * (counts[i] - 1) + Δ p.curr i⟩
        else p
    )
    ({} : Pos)
  |>.dist |> toString


#guard part2' "rybryb" == part2 "rybryb"
#guard part2' "vrvbvg" == "33"
#guard part2 "roygbvroygbvroygbv" == "103"

/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

/-! Compile-time checks: these run on every `lake build` and in the editor.

def example1 : String := ""
#guard part1 example1 == ""
-/

end Aoc.Y26.Day02
