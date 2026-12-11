import Aoc.Solution
import Std.Data.HashMap
open Std


/-!
# Day 05

https://adventofcode.com/2026/day/5
-/

namespace Aoc.Y26.Day05

def ex := "[9] [*9] [/2] [1->9] [oct] [bksp]"

inductive Operator where
  | oct
  | bksp
  | put (n : Fin 10)
  | mul (n : Fin 10)
  | div (n : Fin 10)
  | swap (a b : Fin 10)
deriving Inhabited

def Operator.fromString : String.Slice -> Operator
  | s => match s.chars.toList with
    | ['[','o','c','t',']'] => oct
    | ['[','b','k','s','p',']'] => bksp
    | ['[',a,']'] => put <| c2d a
    | ['[',a,b,']'] => if a == '*'
      then mul <| c2d b
      else div <| c2d b
    | ['[',a,'-','>',b,']'] => swap (c2d a) (c2d b)
    | x => panic! s!"Unknown operator {x.toString}"
  where c2d (c: Char) : Fin 10 := c.toString.toNat! |> Fin.ofNat 10

instance : ToString Operator where
  toString
    | .bksp => "[bksp]"
    | .oct => "[oct]"
    | .put a => s!"[{a}]"
    | .mul a => s!"[*{a}]"
    | .div a => s!"[/{a}]"
    | .swap a b => s!"[{a}->{b}]"

abbrev Display := Array (Fin 10)

def Display.toNat (d : Display) : Nat :=
  d.reverse.zipIdx.map (λ (n, i) => 10^i*n) |>.sum

partial def Display.ofNat (n : Nat) : Display :=
  helper n |>.reverse|>.toArray
  where helper (n : Nat) : List (Fin 10) :=
      let rem := Fin.ofNat 10 n
      match n / 10 with
        |   0 => [rem]
        | div => rem :: helper div

partial def toOctal (n : Nat) : Display :=
  helper n |>.reverse.map (·.castLE (by decide))|>.toArray
  where helper (n : Nat) : List (Fin 8) :=
      let rem := Fin.ofNat 8 n
      match n / 8 with
        |   0 => [rem]
        | div => rem :: helper div

--#eval toOctal 123 == #[1,7,3]
--#eval toOctal 173 == #[2,5,5]

def apply (op : Operator) (d : Display) : Display :=
  match op with
  | .bksp => if d.size <= 1 then #[0] else d.pop
  | .oct => toOctal d.toNat
  | .put n => d.push n
  | .mul n => d.toNat * n |> Display.ofNat 
  | .div n => d.toNat / n |> Display.ofNat
  | .swap a b => d.map (λ c => if c == a then b else c)


def parse (input: String) : Array Operator :=
  input.trimAscii.split Char.isWhitespace
  |>.map Operator.fromString
  |>.toArray

--#eval apply (ops[0]!) #[] |> apply  (ops[1]!) |> apply (ops[3]!)

abbrev Counter := HashMap Nat Nat

def count : Counter -> Nat -> Counter
  | acc, n  => acc.insert n (acc.getD n 0 + 1)

/-- Part 1. -/
def part1 (input : String) : String :=
  let ops := parse input
  Id.run do
    let mut counter : Counter := {}
    counter := count counter 0
    for a in ops do
      let mut ax := apply a #[0]
      counter := count counter ax.toNat
      for b in ops do
        let mut bx := apply b ax
        counter := count counter bx.toNat
        for c in ops do
          counter := count counter (apply c bx |>.toNat)
    return counter.keys.sum |> toString

-- #eval part1 ex

structure State where
  ops : Array Operator
  counter : Counter := {}

partial def dfs (ops : Array Operator) (d : Display) (c : Counter) : Counter :=
  ops.foldr (λ op c =>
    let cand := apply op d; 
    if cand.size > 4 || c.contains cand.toNat
      then c
      else dfs ops cand <| count c (cand.toNat)
  ) c

/-- Part 2. -/
def part2 (input : String) : String :=
  dfs (parse input) #[0] {} |>.keys.sum |> toString

/-- Both parts, registered in `Aoc.Y26.days`. -/
def solution : Solution := { part1, part2 }

/-! Compile-time checks: these run on every `lake build` and in the editor.

def example1 : String := ""
#guard part1 example1 == ""
-/

end Aoc.Y26.Day05
