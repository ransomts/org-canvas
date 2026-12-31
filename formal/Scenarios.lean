import PushModel.Model
import Std.Data.HashSet

/-! Print scenarios and the model's predictions as Emacs Lisp plists.

Worlds, configurations and environments are crossed in full.  The rows
printed are the first of every kind of behaviour the model shows, every
ordinary world under a calm batch sync with at most one switch thrown,
and one scenario in 20011 of all the rest.  The last two groups do not
depend on what the model thinks matters, so an input it wrongly ignores
is still put to the real code. -/

open PushModel

/-- Every combination, in order. -/
local instance : Monad List where
  pure a := [a]
  bind l f := l.flatMap f

def items : List (List Item) := do
  let own ← [[], [⟨5, 0, 1, 100⟩], [⟨5, 0, 0, 100⟩], [⟨5, 0, 1, 500⟩],
             [⟨5, 0, 7, 500⟩], [⟨5, 2, 7, 500⟩]]
  let (before, after) ←
    [([], []), ([⟨3, 0, 3, 90⟩], []), ([⟨3, 0, 3, 90⟩], [⟨8, 0, 4, 95⟩])]
  return before ++ own ++ after

def headings : List Heading := do
  let stamp ← [none, some 5]
  let base ← [none, some 100]
  let hash ← [none, some (0, 0), some (0, 1)]
  return ⟨0, 1, stamp, base, hash⟩

def worlds : List World := do
  let its ← items
  let h ← headings
  let header ← [none, some 240, some 540]
  return ⟨⟨its, 10, 1000⟩, h, header⟩

def configs : List Config := do
  let detect ← [true, false]
  let onC ← [OnConflict.skip, .push, .pull]
  let onD ← [OnDuplicate.skip, .adopt, .create]
  let dry ← [false, true]
  return ⟨detect, onC, onD, dry⟩

def envs : List Env := do
  let snap ← [false, true]
  let check ← [false, true]
  let srch ← [false, true]
  let fault ← [Fault.ok, .timeoutLanded, .timeoutLost]
  let btw ← [Interference.none, .edit 2 7, .delete]
  return ⟨snap, check, srch, fault, btw, 6000⟩

def bump (b : Bool) : Nat := if b then 1 else 0

/-- How many switches are away from a calm batch sync. -/
def distance (c : Config) (e : Env) : Nat :=
  bump (!c.detect) + bump (c.onConflict != .skip)
    + bump (c.onDuplicate != .skip) + bump c.dryRun
    + bump e.snapshotFails + bump e.checkFails + bump e.searchFails
    + bump (e.fault != .ok) + bump (e.between != .none)

/-- The base worlds of the second group. -/
def basic (w : World) : Bool :=
  w.header == some 240 && (w.canvas.titled 0).length ≤ 1 &&
  match w.heading.stamp with
  | some _ => w.heading.base == some 100 && w.heading.hash != none
  | none => w.heading.base == none && w.heading.hash == none

def sexp {α} (f : α → String) : Option α → String
  | none => "nil"
  | some a => f a

def list {α} (f : α → String) (l : List α) : String :=
  "(" ++ " ".intercalate (l.map f) ++ ")"

def ofItem (it : Item) : String :=
  s!"({it.id} {it.title} {it.body} {it.updated})"

def ofPair (p : Nat × Nat) : String := s!"({p.1} {p.2})"

def ofWorld (w : World) : String :=
  s!"(:items {list ofItem w.canvas.items} :next {w.canvas.nextId}"
    ++ s!" :clock {w.canvas.clock} :title {w.heading.title}"
    ++ s!" :body {w.heading.body} :stamp {sexp toString w.heading.stamp}"
    ++ s!" :base {sexp toString w.heading.base}"
    ++ s!" :hash {sexp ofPair w.heading.hash}"
    ++ s!" :header {sexp toString w.header})"

def ofBool (b : Bool) : String := if b then "t" else "nil"

def ofConfig (c : Config) : String :=
  let onC := match c.onConflict with
    | .push => "push" | .pull => "pull" | .skip => "skip"
  let onD := match c.onDuplicate with
    | .adopt => "adopt" | .skip => "skip" | .create => "create"
  s!"(:detect {ofBool c.detect} :conflict {onC} :duplicate {onD}"
    ++ s!" :dry-run {ofBool c.dryRun})"

def ofEnv (e : Env) : String :=
  let fault := match e.fault with
    | .ok => "nil" | .timeoutLanded => "landed" | .timeoutLost => "lost"
  let btw := match e.between with
    | .none => "nil" | .edit t b => s!"(edit {t} {b})" | .delete => "(delete)"
  s!"(:list-fails {ofBool e.snapshotFails} :read-fails {ofBool e.checkFails}"
    ++ s!" :search-fails {ofBool e.searchFails} :fault {fault} :between {btw})"

def ofRequest : Request → String
  | .list => "(list)"
  | .read id => s!"(read {id})"
  | .search t => s!"(search {t})"
  | .put id => s!"(put {id})"
  | .post => "(post)"

def ofOutcome : Outcome → String
  | .skipped => "skipped" | .synced => "synced" | .conflict => "conflict"
  | .pulled => "pulled" | .duplicate => "duplicate" | .failed => "failed"
  | .dryRun => "dry-run" | .dryRunConflict => "dry-run-conflict"
  | .gone => "gone"

def ofResult (r : Result) : String :=
  s!"(:outcome {ofOutcome r.outcome} :requests {list ofRequest r.requests}"
    ++ s!"\n   :world {ofWorld r.world})"

/-- What a run did, apart from the values it did it to. -/
def behaviour (w : World) (r : Result) : String :=
  let h := w.heading
  let h' := r.world.heading
  let changed := [h'.title != h.title, h'.stamp != h.stamp, h'.base != h.base,
    h'.hash != h.hash, h'.hash.isSome, r.world.header != w.header,
    r.world.canvas.items != w.canvas.items]
  s!"{ofOutcome r.outcome} {list ofRequest r.requests} {changed}"

def main : IO Unit := do
  let out ← IO.getStdout
  out.putStrLn ";; Written by formal/regenerate.sh from formal/Scenarios.lean -*- lisp-data -*-"
  out.putStrLn ";; Do not edit: change the model and run the script."
  let mut seen : Std.HashSet String := {}
  let mut n := 0
  let mut all := 0
  out.putStrLn "("
  for c in configs do
    for e in envs do
      let d := distance c e
      for w in worlds do
        all := all + 1
        let r := push c e w
        let key := behaviour w r
        let new := !seen.contains key
        if new then seen := seen.insert key
        if new || (d ≤ 1 && basic w) || all % 20011 == 0 then
          n := n + 1
          out.putStrLn s!"(:config {ofConfig c}\n :env {ofEnv e}\n :world {ofWorld w}\n :expect {ofResult r})"
  out.putStrLn ")"
  IO.eprintln s!"{n} scenarios printed of {all}; {seen.size} kinds of behaviour"
