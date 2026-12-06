import Aoc.Solution

/-!
# Day 03

https://adventofcode.com/2026/day/3
-/

namespace Aoc.Y26.Day03

def e1 := "#...#
.....
.....
.....
#...#"

def e2 := "#.###
.##.#
##.##
.#.#.
.##.#"

def e3 := "#.###
.##.#
##.##
.#.#.
.##.#"

def e4 := "#..#
.##.
.##.
#..#"

abbrev Grid := Array (Array Bool)

def Grid.height (g : Grid) : Nat :=
  g.size

def Grid.width (g : Grid) : Nat :=
  g[0]!.size

def Grid.render (g : Grid) : String :=
  "\n".intercalate <| g.toList.map λ row =>
    String.ofList <| row.toList.map λ v => if v then '#' else '.'

def toBits : Char -> Option Bool
  | '.' => some false
  | '#' => some true
  | _   => none

def toGrid (input: String) : Grid :=
  input.trimAscii.split Char.isWhitespace
  |>.map
    (λ a => a.chars.filterMap toBits |>.toArray)
  |>.toArray

abbrev Point := Nat × Nat

/-- square, size d, rot r  --/
def getSquare (p : Point) (d : Nat) (r : Nat) : List Point :=
  [
    (p.fst,         p.snd + r), -- top left
    (p.fst + r,     p.snd + d), -- top right
    (p.fst + d,     p.snd + d - r), -- bottom right
    (p.fst + d - r, p.snd) -- bottom left
  ]

def checkPoints (g : Grid) (ps : List Point) : Bool :=
  ps.all (λ p => g[p.fst]![p.snd]!)

def countSizes (g : Grid) (p : Point) : Nat :=
  let maxHeight := g.height - p.fst;
  let maxWidth := g.width - p.snd;
  (1...(min maxHeight maxWidth)).toList
  |>.countP (λ d => getSquare p d 0 |> checkPoints g)


#eval toGrid e1 |>.render
#eval countSizes (toGrid e1) (1, 1)
#eval List.range 0|>.countP (λ _ => true)
#eval let g := toGrid e1; let p := (0, 0);
  (g.height - p.fst - 1, g.width - p.snd - 1)

/-- Part 1. -/
def part1 (input : String) : String :=
  let g := toGrid input;
  List.range (g.height - 1)
  |>.map (λ h => List.range (g.width - 1)
    |>.map (λ w => countSizes g (h, w))
    |>.sum)
  |>.sum
  |> toString

#eval e4
#eval part1 e4

def countSizesAndRotations (g : Grid) (p : Point) : Nat :=
  let maxHeight := g.height - p.fst;
  let maxWidth := g.width - p.snd;
  (1...(min maxHeight maxWidth)).toList.map (
    λ d => (0...d).toList.countP
      λ r => getSquare p d r |> checkPoints g)
  |>.sum

/-- Part 2. -/
def part2 (input : String) : String :=
  let g := toGrid input;
  List.range (g.height - 1)
  |>.map (λ h => List.range (g.width - 1)
    |>.map (λ w => countSizesAndRotations g (h, w))
    |>.sum)
  |>.sum
  |> toString

/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

/-! Compile-time checks: these run on every `lake build` and in the editor.

def example1 : String := ""
#guard part1 example1 == ""
-/

end Aoc.Y26.Day03
