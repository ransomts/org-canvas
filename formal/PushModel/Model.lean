/-!
# One heading's push in a file sync

A model of what `org-canvas--sync-execute-pipeline` and
`org-canvas--push-to-api` do TODAY, bugs included, for a file that holds
one heading of an ordinary feature (no child items, no dates, no
follow-up).  `test/org-canvas-push-model-test.el` runs the real code
against the scenarios this model predicts.

Titles, bodies, ids and times (seconds on Canvas's clock) are numbers.
A payload hash is modelled as the content it was taken of, so two
different contents never share a hash.
-/

namespace PushModel

structure Item where
  id : Nat
  title : Nat
  body : Nat
  updated : Nat
deriving Repr, DecidableEq

structure Canvas where
  items : List Item
  nextId : Nat
  clock : Nat
deriving Repr, DecidableEq

/-- `stamp` is CANVAS_ID, `base` CANVAS_UPDATED_AT, `hash` PAYLOAD_HASH. -/
structure Heading where
  title : Nat
  body : Nat
  stamp : Option Nat
  base : Option Nat
  hash : Option (Nat × Nat)
deriving Repr, DecidableEq

/-- `header` is the file's #+LAST_SYNCED. -/
structure World where
  canvas : Canvas
  heading : Heading
  header : Option Nat
deriving Repr, DecidableEq

/-- The answer at a conflict: a strategy, or what the user types. -/
inductive OnConflict | push | pull | skip
deriving Repr, DecidableEq

inductive OnDuplicate | adopt | skip | create
deriving Repr, DecidableEq

structure Config where
  detect : Bool
  onConflict : OnConflict
  onDuplicate : OnDuplicate
  dryRun : Bool
deriving Repr, DecidableEq

/-- What happens to the write Canvas would otherwise accept. -/
inductive Fault | ok | timeoutLanded | timeoutLost
deriving Repr, DecidableEq

/-- What somebody else does to the heading's item between the conflict
check and the PUT. -/
inductive Interference | none | edit (title body : Nat) | delete
deriving Repr, DecidableEq

structure Env where
  snapshotFails : Bool
  checkFails : Bool
  searchFails : Bool
  fault : Fault
  between : Interference
  /-- The local clock, which a conflict pull writes to the header. -/
  now : Nat
deriving Repr, DecidableEq

inductive Request
  | list | read (id : Nat) | search (title : Nat) | put (id : Nat) | post
deriving Repr, DecidableEq

def Request.isWrite : Request → Bool
  | .put _ | .post => true
  | _ => false

inductive Outcome
  | skipped | synced | conflict | pulled | duplicate | failed
  | dryRun | dryRunConflict
deriving Repr, DecidableEq

structure Result where
  world : World
  requests : List Request
  outcome : Outcome
deriving Repr, DecidableEq

/-! ## Canvas -/

def Canvas.byId (cv : Canvas) (id : Nat) : Option Item :=
  cv.items.find? (fun it => it.id == id)

def Canvas.titled (cv : Canvas) (title : Nat) : List Item :=
  cv.items.filter (fun it => it.title == title)

/-- Give item `id` a new content; its `updated_at` becomes the clock. -/
def Canvas.set (cv : Canvas) (id title body : Nat) : Canvas :=
  { cv with
    items := cv.items.map fun it =>
      if it.id == id then ⟨it.id, title, body, cv.clock⟩ else it
    clock := cv.clock + 1 }

def Canvas.add (cv : Canvas) (title body : Nat) : Canvas :=
  { items := cv.items ++ [⟨cv.nextId, title, body, cv.clock⟩]
    nextId := cv.nextId + 1
    clock := cv.clock + 1 }

def Canvas.remove (cv : Canvas) (id : Nat) : Canvas :=
  { cv with
    items := cv.items.filter (fun it => it.id != id)
    clock := cv.clock + 1 }

def Interference.apply (i : Interference) (id : Nat) (cv : Canvas) : Canvas :=
  match i with
  | .none => cv
  | .edit t b => cv.set id t b
  | .delete => cv.remove id

/-! ## The heading -/

/-- `org-canvas--conflict-baseline`: the stamp, else the file's header. -/
def World.baseline (w : World) : Option Nat :=
  w.heading.base.or w.header

/-- `org-canvas--sync-advance-file-header`: rounded up to the next
minute, and never moved back. -/
def advance (header : Option Nat) (updated : Nat) : Option Nat :=
  let new := (updated / 60 + 1) * 60
  match header with
  | some old => if old < new then some new else some old
  | none => some new

/-- Finalize: stamp the heading from the item Canvas answered with. -/
def World.stampFrom (w : World) (cv : Canvas) (it : Item) : World :=
  { canvas := cv
    heading := { w.heading with
      stamp := some it.id
      base := some it.updated
      hash := some (w.heading.title, w.heading.body) }
    header := advance w.header it.updated }

/-- `org-canvas--adopt-stamp`. -/
def World.adopt (w : World) (it : Item) : World :=
  { w with heading := { w.heading with
      stamp := some it.id, base := some it.updated, hash := none } }

/-- `org-canvas--conflict-pull-local`. -/
def World.pull (w : World) (it : Item) (now : Nat) : World :=
  { w with
    heading := { title := it.title, body := it.body, stamp := w.heading.stamp
                 base := some it.updated, hash := none }
    header := some now }

/-! ## The push -/

/-- `org-canvas--search-item`: the first item whose title matches.  A
search that fails answers nothing, as one that finds nothing does. -/
def search (e : Env) (cv : Canvas) (title : Nat) : Option Item :=
  if e.searchFails then none else cv.items.find? (fun it => it.title == title)

/-- `org-canvas--handle-timeout-recovery`.  An item under the title is
taken for the one the timed-out request wrote. -/
def afterTimeout (e : Env) (w : World) (cv : Canvas) (reqs : List Request) :
    Result :=
  let reqs := reqs ++ [.search w.heading.title]
  match search e cv w.heading.title with
  | some it => ⟨w.stampFrom cv it, reqs, .synced⟩
  | none => ⟨{ w with canvas := cv }, reqs, .failed⟩

def sendPost (e : Env) (w : World) (cv : Canvas) (reqs : List Request) :
    Result :=
  let h := w.heading
  let cv' := cv.add h.title h.body
  let reqs := reqs ++ [.post]
  match e.fault with
  | .ok => ⟨w.stampFrom cv' ⟨cv.nextId, h.title, h.body, cv.clock⟩, reqs, .synced⟩
  | .timeoutLanded => afterTimeout e w cv' reqs
  | .timeoutLost => afterTimeout e w cv reqs

/-- `org-canvas--recovery-update-twin`; a timeout here is not recovered. -/
def sendTwinPut (e : Env) (w : World) (cv : Canvas) (twin : Item)
    (reqs : List Request) : Result :=
  let h := w.heading
  let cv' := cv.set twin.id h.title h.body
  let reqs := reqs ++ [.put twin.id]
  match e.fault with
  | .ok => ⟨w.stampFrom cv' ⟨twin.id, h.title, h.body, cv.clock⟩, reqs, .synced⟩
  | .timeoutLanded => ⟨{ w with canvas := cv' }, reqs, .failed⟩
  | .timeoutLost => ⟨{ w with canvas := cv }, reqs, .failed⟩

/-- `org-canvas--handle-404-retry`. -/
def after404 (c : Config) (e : Env) (w : World) (cv : Canvas)
    (reqs : List Request) : Result :=
  if c.onDuplicate = .create then sendPost e w cv reqs
  else
    let reqs := reqs ++ [.search w.heading.title]
    match search e cv w.heading.title with
    | some twin => sendTwinPut e w cv twin reqs
    | none => sendPost e w cv reqs

def sendPut (c : Config) (e : Env) (w : World) (id : Nat)
    (reqs : List Request) : Result :=
  let h := w.heading
  let cv := e.between.apply id w.canvas
  let reqs := reqs ++ [.put id]
  match cv.byId id with
  | none => after404 c e w cv reqs
  | some _ =>
    let cv' := cv.set id h.title h.body
    match e.fault with
    | .ok => ⟨w.stampFrom cv' ⟨id, h.title, h.body, cv.clock⟩, reqs, .synced⟩
    | .timeoutLanded => afterTimeout e w cv' reqs
    | .timeoutLost => afterTimeout e w cv reqs

/-- `org-canvas--conflict-check`: the item, when it is newer than the
baseline.  A failed read and a missing item both answer no conflict. -/
def newer (e : Env) (w : World) (id : Nat) : Option Item :=
  match w.baseline with
  | none => none
  | some b =>
    if e.checkFails then none
    else match w.canvas.byId id with
      | some it => if b < it.updated then some it else none
      | none => none

/-- The check's own request; without a baseline nothing is read. -/
def checkRequests (w : World) (id : Nat) : List Request :=
  if w.baseline = none then [] else [.read id]

def update (c : Config) (e : Env) (w : World) (id : Nat)
    (reqs : List Request) : Result :=
  if c.detect then
    let reqs := reqs ++ checkRequests w id
    match newer e w id with
    | none => sendPut c e w id reqs
    | some it =>
      match c.onConflict with
      | .push => sendPut c e w id reqs
      | .pull => ⟨w.pull it e.now, reqs, .pulled⟩
      | .skip => ⟨w, reqs, .conflict⟩
  else sendPut c e w id reqs

/-- A sync reads the list once, only with conflict detection on. -/
def readable (c : Config) (e : Env) : Bool := c.detect && !e.snapshotFails

/-- What the snapshot says of `title`; nothing when there is none. -/
def held (c : Config) (e : Env) (w : World) : List Item :=
  if readable c e then w.canvas.titled w.heading.title else []

/-- `org-canvas--push-guard-duplicate`, then the POST or adopted PUT. -/
def create (c : Config) (e : Env) (w : World) (reqs : List Request) : Result :=
  match held c e w, c.onDuplicate with
  | [], _ | _, .create => sendPost e w w.canvas reqs
  | [it], .adopt => update c e (w.adopt it) it.id reqs
  | _, _ => ⟨w, reqs, .duplicate⟩

/-- `org-canvas--sync-remote-drifted-p`, from the snapshot. -/
def drifted (c : Config) (e : Env) (w : World) (id : Nat) : Bool :=
  readable c e &&
    match w.canvas.byId id, w.baseline with
    | some it, some b => decide (b < it.updated)
    | _, _ => false

def listRequests (c : Config) : List Request :=
  if c.detect then [.list] else []

/-- `org-canvas--sync-backfill-baseline`. -/
def backfill (c : Config) (e : Env) (w : World) (id : Nat) : World :=
  if readable c e && !c.dryRun && w.header.isSome && w.heading.base.isNone then
    match w.canvas.byId id with
    | some it => { w with heading := { w.heading with base := some it.updated } }
    | none => w
  else w

def Heading.unchanged (h : Heading) : Bool := h.hash == some (h.title, h.body)

/-- `org-canvas--sync-dry-run-entry`. -/
def preview (c : Config) (e : Env) (w : World) : Outcome :=
  match w.heading.stamp with
  | some id => if drifted c e w id then .dryRunConflict else .dryRun
  | none => if held c e w = [] then .dryRun else .dryRunConflict

/-- `org-canvas--sync-execute-pipeline`. -/
def push (c : Config) (e : Env) (w : World) : Result :=
  let reqs := listRequests c
  match w.heading.stamp with
  | some id =>
    if w.heading.unchanged && !drifted c e w id then
      ⟨backfill c e w id, reqs, .skipped⟩
    else if c.dryRun then ⟨w, reqs, preview c e w⟩
    else update c e w id reqs
  | none =>
    if c.dryRun then ⟨w, reqs, preview c e w⟩
    else create c e w reqs

end PushModel
