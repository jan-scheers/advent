import Aoc.Solution

/-!
# Day 04

https://adventofcode.com/2026/day/4
-/

namespace Aoc.Y26.Day04


def colors : Vector Char 6 := #v['r', 'o', 'y', 'g', 'b', 'v']

abbrev Cell := Option (Fin 6)

def toColors (input: String.Slice) : Array Cell :=
  input.trimAscii.chars
  |>.map colors.finIdxOf?
  |>.toArray

def lines (input : String) : List String.Slice :=
  input.trimAscii.split Char.isWhitespace |>.toList


def printColors (cs : Array Cell) : String :=
  String.ofList <| cs.toList.map λ i => match i with
    | some i => colors[i]
    | none => '?'

def ex := "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"

/-- `none` = conflict, else give result --/
def checkCell: Cell -> Cell -> Option Cell
  | some a, some b => if a == b then some (some a) else none
  |      a,      b => some (a <|> b)


partial def solve (input : Array Cell) : Option Nat :=
  (1...=input.size).toList.find? λ n =>
    iter input.toSubarray <| Array.replicate n none

  where iter (slice : Subarray Cell) (word : Array Cell) : Bool :=
    match Array.zipWithM checkCell slice[*...word.size] word with
      | none => false
      | some #[] => true
      | some next => iter slice[word.size...*] next

/-- Part 1. -/
def part1 (input : String) : String :=
  lines input
  |>.filterMap (λ input => solve <| toColors input)
  |>.sum
  |> toString

def ex2 := "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r"


/-- Part 2. -/
def part2 (input : String) : String :=
  input.trimAscii.chars.filter (!·.isWhitespace)
  |>.toList |> String.ofList |> toColors
  |> solve
  |>.get! |> toString


/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

/-! Compile-time checks: these run on every `lake build` and in the editor.

def example1 : String := ""
#guard part1 example1 == ""
-/

end Aoc.Y26.Day04
