#check (1 - 2 : Int)
def hello := "Hello"

def maximum (n : Nat) (k : Nat) : Nat :=
  if n < k then
    k
  else n

#eval maximum 2 3


def joinWith (a: String) (b: String) (c: String) :=
  String.append b (String.append a c)

#eval joinWith ", " "A" "B"
#check joinWith ", "

structure Prism where
  h : Float
  w : Float
  d : Float

def volume (p : Prism) :=
  p.h * p.w * p.d

#eval volume {h:=2, w:=3, d:=4}

structure Point where
  x : Float
  y : Float

structure Segment where
  a : Point
  b : Point

def length (s: Segment) :=
  ((s.a.y - s.b.y) ^ 2 + (s.a.x - s.b.x) ^ 2)^(0.5)

#eval length {a:={x:=0, y:=0}, b:={x:=1, y:=1}}

structure PPoint (α : Type) where
  x : α
  y : α

def replaceX (α : Type) (p : PPoint α) (x' : α) :=
  { p with x := x'}

#check replaceX


def List.last? {α : Type} : List α -> Option α
  | [] => none
  | [x] => some x
  |  _ :: xs => xs.last?

#eval ([]:List Nat).last?

def List.findFirst? {α : Type} (xs : List α) (predicate : α → Bool) : Option α :=
  match xs with
  | [] => none
  | x :: xs => if predicate x then some x else xs.findFirst? predicate

#eval ([0,1,2,1,0]).findFirst? (· == 2)

def Prod.switch {α β : Type} (pair : α × β) : β × α :=
  match pair with
  | (a, b) => (b, a)


def PetName : Type := String ⊕ String

inductive PetName' : Type where
  | dog (name: String)
  | cat (name: String)

def pets : List PetName' := [PetName'.dog "Left", PetName'.cat "Right"]

def howManyDogs (pets : List PetName') : Nat :=
  match pets with
  | [] => 0
  | PetName'.dog _ :: morePets => howManyDogs morePets + 1
  | PetName'.cat _ :: morePets => howManyDogs morePets

#eval howManyDogs pets

def List.take' {α : Type}  (xs : List α) (n : Nat) : List α :=
  match xs, n with
    | _, 0 => []
    | [], _ => []
    | x :: rest, Nat.succ n' => x :: rest.take' n'

#eval ([3]).take' 2


def distribute {α β γ : Type} : α × (β ⊕ γ) -> (α × β) ⊕ (α × γ)
    | (a, Sum.inl b) => Sum.inl (a, b)
    | (a, Sum.inr c) => Sum.inr (a, c)

def factor  {α β γ : Type} : (α × β) ⊕ (α × γ) -> α × (β ⊕ γ)
  | Sum.inl (a, b) => (a, Sum.inl b)
  | Sum.inr (a, c) => (a, Sum.inr c)

def double {α : Type} : Bool × α -> α ⊕ α
  | (false, a) => Sum.inl a
  | (true,  a) => Sum.inr a

def undouble {α : Type} : α ⊕ α -> Bool × α 
  | Sum.inl a => (false, a)
  | Sum.inr a => (true, a)

def main : IO Unit := do
  let englishGreeting := IO.println "Hello!"
  IO.println "Bonjour!"
  englishGreeting
  englishGreeting
  englishGreeting
  englishGreeting

def third {α : Type} (xs : List α) (ok : xs.length > 2) : α := xs[2]

#eval third [1,2,3] (by decide)

structure Pos where
  succ ::
  pred : Nat


instance : Add Pos where
  add
   | ⟨a⟩, ⟨b⟩ => ⟨a + b + 1⟩

instance : Mul Pos where
  mul
    | ⟨a⟩, ⟨b⟩ => ⟨(a+1)*(b+1)-1⟩

instance : ToString Pos where
  toString
   | ⟨a⟩ => s!"{a+1}"
  
instance {n : Nat} : OfNat Pos (n + 1) where
  ofNat := ⟨n⟩

#eval (3 : Pos) * (4 : Pos)
#eval (7 : Pos) + (8 : Pos)

structure Even where
  half : Nat

instance : Add Even where
  add
    | ⟨a⟩, ⟨b⟩ => ⟨a + b⟩

instance : Mul Even where
  mul
    | ⟨a⟩, ⟨b⟩ => ⟨a * b * 2⟩

instance : ToString Even where
  toString
    | ⟨a⟩ => s!"{a*2}"

instance : OfNat Even 0 where
  ofNat := ⟨0⟩

instance {n : Nat} [prev : OfNat Even n] : OfNat Even (n + 2) where
  ofNat := prev.ofNat + ⟨1⟩

#eval (2 : Even) + (2 : Even) 
#eval (254 : Even)

theorem add_fun : (fun (x : Nat) => 1 + x) = (Nat.succ ·) := 
  funext fun x => Nat.add_comm 1 x

instance {α : Type} [Mul α] : HMul (PPoint α) α (PPoint α) where
  hMul
    | ⟨a, b⟩, c => ⟨a * c, b * c⟩

#eval (⟨2, 3⟩ : PPoint Float) * 0.6
#eval {x := 2.5, y := 3.7 : PPoint Float} * 2.0
