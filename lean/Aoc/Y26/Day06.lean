import Aoc.Solution
import Std.Data.HashMap
import Std.Data.HashSet
open Std

/-!
# Day 06

https://adventofcode.com/2026/day/6
-/

namespace Aoc.Y26.Day06

def ex := "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"


abbrev Graph := HashMap Nat (HashSet Nat)

def Graph.n (g : Graph) : Nat :=
  Nat.sqrt g.size

def toGraph (input : String ) : Graph := 
  input.trimAscii.split Char.isWhitespace|>.map (λ line =>
    match line.split "-" |>.toList with
      | [a, b] => (a.toNat!, b.split ',' |>.map (String.Slice.toNat! ·)|>.toHashSet)
      | _ => unreachable!
    )|>.fold (λ acc (k, vs) =>
      Id.run do
        let mut acc := acc.insert k (acc.getD k {} ∪ vs)
        for v in vs do
          acc := acc.insert v (acc.getD v {} |>.insert k)
        return acc
    ) {}

#eval toGraph ex

abbrev Grid := Array (Array Nat)



def toGrid (g : Graph) : Grid :=
  let first := firstRow g
  let start := g.get! first[0]! |>.iter.find? (· != first[1]!)|>.get!
  let second := nextRow g first start;
  (2...g.n).toList.foldl (
    λ grid i => 
      let corner := g.get! grid[i-1]![0]! 
        |>.iter.find? (λ p => p != grid[i-2]![0]! && p != grid[i-1]![1]!)|>.get!
      let next := nextRow g grid[i-1]! corner;
      grid.push next
  ) #[first, second]
  where
    firstRow (g : Graph) : Array Nat :=
      Id.run do
        let mut ptr := findCorner g;
        let mut row := Array.replicate g.n 0;
        row := row.set! 0 ptr;
        ptr : Nat := g.get! ptr |>.iter.first?.get!
        row := row.set! 1 ptr;
        for i in (2...g.n) do
          ptr := g.get! ptr |>.iter.find? (
            λ p => ((g.get! p|>.size) < 4) && (row[i-2]! != p))
          |>.get!
          row := row.set! i ptr
        return row

    findCorner (g : Graph) : Nat :=
      g.iter.find? (λ (_, vs) => vs.size == 2)|>.get!.fst

    nextRow (g : Graph) (prev : Array Nat) (start : Nat) : Array Nat :=
      Id.run do
        let mut row : Array Nat := Array.replicate g.n 0;
        row := row.set! 0 start;
        let mut ptr := start;
        for i in (1...g.n) do
          ptr := g.get! ptr |>.iter.find? (
            λ p => p != prev[i-1]! && (g.get! p |>.iter.any (· == prev[i]!))
          )|>.get!
          row := row.set! i ptr
        return row

#eval toGraph ex |> toGrid

/-- Part 1. -/
def part1 (input : String) : String :=
  let g := toGraph input
  let grid := toGrid g;
  grid[g.n/2]![g.n/2]! |> toString


abbrev Point := Int × Int
instance : Add Point := ⟨λ (a, b) (c, d) => (a + c, b + d)⟩ 
instance : Sub Point := ⟨λ (a, b) (c, d) => (a - c, b - d)⟩ 
abbrev Tf := Point -> Point

def flip : List Tf :=
  [
    λ (x, y) => (x,   y), 
    λ (x, y) => (y,   x)
  ]

def rot : Nat -> List Tf
  | n => [
    λ (x, y) => (x,   y),
    λ (x, y) => (n-y, x), 
    λ (x, y) => (n-x, n-y),
    λ (x, y) => (y,   n-x)
  ]

def orientations : Nat -> List Tf
  | n => flip.flatMap 
    λ f => rot n |>.map
      λ g => f ∘ g


def findCoord (g : Grid) (n : Nat) : Point :=
  Id.run do
    for i in 0...g.size do
      for j in 0...g.size do
        if g[i]![j]! == n
        then return (i,j)
    return (0, 0)


/-- Part 2. -/
def part2 (input : String) : String :=
  let graph := toGraph input
  let grid := toGrid <| graph
  let year := findCoord grid 2026;
  let targets : List Point := [(47, 30), (29, 59), (56, 35)]
  let current : List Point := [1, 2, 3].map (findCoord grid ·)
  Id.run do
    for orient in orientations (graph.n - 1) do
      let deltas := targets.zip current |>.map (λ (t, c) => t - orient c);
      if deltas[1...*].toList.all λ d => d == deltas[0]!
      then return orient year + deltas[0]! |> toString
    "nope"

/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

/-! Compile-time checks: these run on every `lake build` and in the editor.

def example1 : String := ""
#guard part1 example1 == ""
-/

end Aoc.Y26.Day06
