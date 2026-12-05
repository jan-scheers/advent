/-!
# Puzzle input

Inputs are cached in `inputs/<year>/<day>.txt` (gitignored: Advent of Code asks
people not to publish them). On a cache miss the input is downloaded with `curl`,
using the session cookie from `$AOC_SESSION` or `~/.config/aoc/session`.

Example inputs go in `inputs/<year>/<day>.ex.txt` by hand.
-/

namespace Aoc.Input

/-- Zero-pad a day number to two digits. -/
def pad2 (n : Nat) : String :=
  if n < 10 then s!"0{n}" else toString n

/-- Where the cached (or example) input for a day lives. -/
def path (year day : Nat) (example_ : Bool := false) : System.FilePath :=
  let suffix := if example_ then ".ex.txt" else ".txt"
  "inputs" / toString year / (pad2 day ++ suffix)

/-- The session cookie, from `$AOC_SESSION` or `~/.config/aoc/session`. -/
def session : IO String := do
  if let some s := (← IO.getEnv "AOC_SESSION") then
    return s.trimAscii.toString
  let some home ← IO.getEnv "HOME" | throw <| .userError "HOME is not set"
  let file : System.FilePath := home / ".config" / "aoc" / "session"
  unless ← file.pathExists do
    throw <| .userError s!"No session cookie: set $AOC_SESSION or write it to {file}"
  return (← IO.FS.readFile file).trimAscii.toString

/-- Fetch a day's input from adventofcode.com. -/
def download (year day : Nat) : IO String := do
  let cookie ← session
  let out ← IO.Process.output {
    cmd := "curl"
    args := #["--silent", "--show-error", "--fail",
      "--user-agent", "advent-of-code-lean-runner (personal use)",
      "--cookie", s!"session={cookie}",
      s!"https://adventofcode.com/{year}/day/{day}/input"]
  }
  if out.exitCode != 0 then
    throw <| .userError s!"Downloading day {day} failed: {out.stderr.trimAscii}"
  return out.stdout

/-- Read the (cached) input for a day, downloading it on first use. -/
def get (year day : Nat) (example_ : Bool := false) : IO String := do
  let p := path year day example_
  if ← p.pathExists then
    return ← IO.FS.readFile p
  if example_ then
    throw <| .userError s!"No example input: paste it into {p}"
  let text ← download year day
  if let some dir := p.parent then IO.FS.createDirAll dir
  IO.FS.writeFile p text
  return text

end Aoc.Input
