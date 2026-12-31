import PushModel.Model

/-! # What the push guarantees, and under which hypotheses

Every hypothesis here that is not a plain definition of the case has a
counterexample in `Counterexamples.lean` showing what happens without it.
-/

namespace PushModel

/-! ## Facts about the model's Canvas -/

theorem Canvas.byId_id {cv : Canvas} {i : Nat} {it : Item}
    (h : cv.byId i = some it) : it.id = i := by
  have := List.find?_some h
  simpa using this

theorem Canvas.byId_mem {cv : Canvas} {i : Nat} {it : Item}
    (h : cv.byId i = some it) : it ∈ cv.items :=
  List.mem_of_find?_eq_some h

theorem find?_set (l : List Item) (i j t b u : Nat) :
    (l.map fun it => if it.id == i then (⟨it.id, t, b, u⟩ : Item) else it).find?
        (fun it => it.id == j) =
      (l.find? (fun it => it.id == j)).map fun it =>
        if it.id == i then ⟨it.id, t, b, u⟩ else it := by
  have h : ((fun it : Item => it.id == j) ∘ fun it : Item =>
      if it.id == i then (⟨it.id, t, b, u⟩ : Item) else it) =
        fun it => it.id == j := by
    funext it; dsimp only [Function.comp]; split <;> rfl
  rw [List.find?_map, h]

theorem Canvas.byId_set (cv : Canvas) (i j t b : Nat) :
    (cv.set i t b).byId j =
      (cv.byId j).map fun it =>
        if it.id == i then ⟨it.id, t, b, cv.clock⟩ else it :=
  find?_set cv.items i j t b cv.clock

theorem Canvas.byId_set_self {cv : Canvas} {i t b : Nat} {it : Item}
    (h : cv.byId i = some it) :
    (cv.set i t b).byId i = some ⟨i, t, b, cv.clock⟩ := by
  have := Canvas.byId_id h
  simp [Canvas.byId_set, h, this]

theorem Canvas.byId_remove_self (cv : Canvas) (i : Nat) :
    (cv.remove i).byId i = none := by
  simp only [Canvas.byId, Canvas.remove, List.find?_eq_none, List.mem_filter]
  intro x hx
  simpa using hx.2

theorem Canvas.byId_remove_ne (cv : Canvas) {i j : Nat} (h : j ≠ i) :
    (cv.remove i).byId j = cv.byId j := by
  simp only [Canvas.byId, Canvas.remove]
  induction cv.items with
  | nil => rfl
  | cons x xs ih =>
    by_cases hx : x.id = i
    · have : x.id ≠ j := fun hj => h (hj ▸ hx)
      simp_all
    · by_cases hj : x.id = j <;> simp_all

/-! ## Well-formed worlds

Canvas hands out fresh ids and its clock never repeats: an assumption
about Canvas, which really has one-second timestamps. -/

structure Canvas.Ok (cv : Canvas) : Prop where
  ids : ∀ it ∈ cv.items, it.id < cv.nextId
  times : ∀ it ∈ cv.items, it.updated < cv.clock

theorem Canvas.Ok.set {cv : Canvas} (h : cv.Ok) (i t b : Nat) :
    (cv.set i t b).Ok := by
  constructor <;> intro it hit <;>
    simp only [Canvas.set, List.mem_map] at hit ⊢ <;>
    obtain ⟨x, hx, rfl⟩ := hit <;>
    have h1 := h.ids x hx <;> have h2 := h.times x hx <;>
    split <;> simp_all <;> omega

theorem Canvas.Ok.add {cv : Canvas} (h : cv.Ok) (t b : Nat) :
    (cv.add t b).Ok := by
  constructor <;> intro it hit <;>
    simp only [Canvas.add, List.mem_append, List.mem_singleton] at hit ⊢ <;>
    rcases hit with hx | rfl
  · have := h.ids it hx; omega
  · simp
  · have := h.times it hx; omega
  · simp

theorem Canvas.Ok.remove {cv : Canvas} (h : cv.Ok) (i : Nat) :
    (cv.remove i).Ok := by
  constructor <;> intro it hit <;>
    simp only [Canvas.remove, List.mem_filter] at hit ⊢
  · exact h.ids it hit.1
  · have := h.times it hit.1; omega

theorem Interference.apply_ok {cv : Canvas} (h : cv.Ok) (i : Interference)
    (id : Nat) : (i.apply id cv).Ok := by
  cases i
  · exact h
  · exact h.set ..
  · exact h.remove ..

theorem Canvas.byId_add_new {cv : Canvas} (h : cv.Ok) (t b : Nat) :
    (cv.add t b).byId cv.nextId = some ⟨cv.nextId, t, b, cv.clock⟩ := by
  have : cv.items.find? (fun it => it.id == cv.nextId) = none := by
    simp only [List.find?_eq_none]
    intro x hx
    have := h.ids x hx
    simp; omega
  simp [Canvas.byId, Canvas.add, List.find?_append, this]

/-! ## 1. A dry run (PUSH-10) -/

/-- A dry run sends no write and leaves Canvas, the heading and the
file's header exactly as they were, whatever goes wrong. -/
theorem dryRun_writes_nothing (c : Config) (e : Env) (w : World)
    (hd : c.dryRun = true) :
    (push c e w).world = w ∧
      ∀ r ∈ (push c e w).requests, r.isWrite = false := by
  have hl : ∀ r ∈ [Request.list], r.isWrite = false := by
    simp [Request.isWrite]
  unfold push
  split
  · split
    · unfold skip; split
      · exact ⟨rfl, by simp [Request.isWrite]⟩
      · exact ⟨by simp [backfill, hd], hl⟩
    · refine ⟨rfl, ?_⟩
      split
      · simp [Request.isWrite]
      · exact hl
  · first | exact ⟨rfl, hl⟩ | (simp only [hd, ite_true]; exact ⟨trivial, hl⟩)

/-! ## 2. Creates (PUSH-27, PUSH-33) -/

section Creates

variable (c : Config) (e : Env) (w : World)

theorem afterTimeout_requests (cv : Canvas) (reqs : List Request) :
    (afterTimeout e w cv reqs).requests = reqs ++ [.search w.heading.title] := by
  unfold afterTimeout; split
  · split <;> rfl
  · rfl

theorem afterPutTimeout_no_post {id : Nat} {cv : Canvas} {reqs : List Request}
    (hr : Request.post ∉ reqs) :
    Request.post ∉ (afterPutTimeout c e w id cv reqs).requests := by
  unfold afterPutTimeout
  split
  · exact hr
  · dsimp only
    split
    · split <;> simp [hr]
    · simp [hr]

theorem sendPut_no_post {id : Nat} {reqs : List Request} {it : Item}
    (hr : Request.post ∉ reqs)
    (hf : (e.between.apply id w.canvas).byId id = some it) :
    Request.post ∉ (sendPut c e w id reqs).requests := by
  unfold sendPut
  simp only [hf]
  have hr' : Request.post ∉ reqs ++ [Request.put id] := by simp [hr]
  cases e.fault
  · exact hr'
  · exact afterPutTimeout_no_post c e w hr'
  · exact afterPutTimeout_no_post c e w hr'

theorem apply_present {cv : Canvas} {i : Interference} {id : Nat} {it : Item}
    (hi : i ≠ .delete) (h : cv.byId id = some it) :
    ∃ it', (i.apply id cv).byId id = some it' := by
  cases i with
  | none => exact ⟨it, h⟩
  | edit t b => exact ⟨_, Canvas.byId_set_self h⟩
  | delete => exact absurd rfl hi

theorem update_no_post {id : Nat} {reqs : List Request} {it : Item}
    (hr : Request.post ∉ reqs)
    (hf : (e.between.apply id w.canvas).byId id = some it) :
    Request.post ∉ (update c e w id reqs).requests := by
  have hc : Request.post ∉ reqs ++ checkRequests w id := by
    unfold checkRequests; split <;> simp [hr]
  unfold update
  split
  · dsimp only
    split
    · exact sendPut_no_post c e w hc hf
    · split
      · exact sendPut_no_post c e w hc hf
      · exact hc
      · exact hc
  · exact sendPut_no_post c e w hr hf

theorem skip_no_post (id : Nat) : Request.post ∉ (skip c e w id).requests := by
  unfold skip; split <;> simp

/-- When the list of what Canvas holds could not be read, an unstamped
heading is not created, unless the strategy says create. -/
theorem unread_list_creates_nothing
    (hs : w.heading.stamp = none)
    (hr : e.snapshotFails = true) (hc : c.onDuplicate ≠ .create) :
    Request.post ∉ (push c e w).requests := by
  unfold push
  rw [hs]
  dsimp only
  split
  · simp
  · simp [create, heldBack, readable, hr, hc]

/-- An unstamped heading whose title the snapshot shows on Canvas is
never created, unless the strategy says create or somebody deletes the
adopted item in mid-push.  With the snapshot unread it is not created
either: `unread_list_creates_nothing`. -/
theorem no_create_when_title_held {it : Item}
    (hs : w.heading.stamp = none)
    (hr : readable e = true)
    (hit : it ∈ w.canvas.items) (ht : it.title = w.heading.title)
    (hc : c.onDuplicate ≠ .create)
    (hi : e.between ≠ .delete) :
    Request.post ∉ (push c e w).requests := by
  have hmem : it ∈ held e w := by
    simp [held, hr, Canvas.titled, hit, ht]
  have hl : Request.post ∉ [Request.list] := by simp
  unfold push
  rw [hs]
  dsimp only
  split
  · exact hl
  · unfold create
    simp only [heldBack, hr, Bool.not_true, Bool.false_and,
      Bool.false_eq_true, ite_false]
    split
    · rename_i h; rw [h] at hmem; simp at hmem
    · contradiction
    · rename_i x h _
      have hx : x ∈ w.canvas.items := by
        have : x ∈ held e w := by rw [h]; simp
        simp only [held, hr, ite_true, Canvas.titled, List.mem_filter] at this
        exact this.1
      -- `byId` finds an item under the adopted id, since one exists.
      have : ∃ y, w.canvas.byId x.id = some y := by
        cases hy : w.canvas.byId x.id with
        | some y => exact ⟨y, rfl⟩
        | none =>
          simp only [Canvas.byId, List.find?_eq_none] at hy
          exact absurd (hy x hx) (by simp)
      obtain ⟨y, hy⟩ := this
      obtain ⟨z, hz⟩ := apply_present hi hy
      exact update_no_post c e (w.adopt x) hl hz
    · exact hl

/-- A stamped heading is created again only if its item is gone at the
moment of the PUT. -/
theorem no_create_when_stamp_live {id : Nat} {it : Item}
    (hs : w.heading.stamp = some id)
    (hf : (e.between.apply id w.canvas).byId id = some it) :
    Request.post ∉ (push c e w).requests := by
  have hl : Request.post ∉ [Request.list] := by simp
  unfold push
  rw [hs]
  dsimp only
  split
  · exact skip_no_post c e w id
  · split
    · dsimp only; split <;> simp
    · exact update_no_post c e w hl hf

theorem sendTwinPut_no_post {cv : Canvas} {tw : Item} {reqs : List Request}
    (hr : Request.post ∉ reqs) :
    Request.post ∉ (sendTwinPut e w cv tw reqs).requests := by
  unfold sendTwinPut; cases e.fault <;> simp [hr]

/-- A list or a search that finds the title says it is held, by somebody other
than the item that is gone. -/
theorem holders_ne_nil {e : Env} {w : World} {id : Nat} {cv : Canvas}
    {twin : Item} (hgone : cv.byId id = none)
    (hit : twin ∈ cv.items) (ht : twin.title = w.heading.title)
    (hq : twin ∈ held e w ∨ e.searchFails = false) :
    holders e w id cv ≠ [] := by
  have hid : twin.id ≠ id := by
    simp only [Canvas.byId, List.find?_eq_none] at hgone
    simpa using hgone twin hit
  unfold holders
  rcases hq with hq | hq
  · intro hnil
    have : twin ∈ (held e w).filter (fun it => it.id != id) :=
      List.mem_filter.mpr ⟨hq, by simp [hid]⟩
    rw [(List.append_eq_nil_iff.mp hnil).1] at this
    cases this
  cases hf : search e cv w.heading.title with
  | none =>
    simp only [search, hq, Bool.false_eq_true, ite_false,
      List.find?_eq_none] at hf
    exact absurd (hf twin hit) (by simp [ht])
  | some t =>
    dsimp only
    split
    · rename_i hk
      have hne : t.id ≠ id := by
        have hm : t ∈ cv.items := by
          simp only [search, hq, Bool.false_eq_true, ite_false] at hf
          exact List.mem_of_find?_eq_some hf
        simp only [Canvas.byId, List.find?_eq_none] at hgone
        simpa using hgone t hm
      obtain ⟨x, hx, hxi⟩ := List.mem_map.mp hk
      intro hnil
      have : x ∈ (held e w).filter (fun it => it.id != id) :=
        List.mem_filter.mpr ⟨hx, by simp [hxi, hne]⟩
      simp only [List.append_nil] at hnil
      rw [hnil] at this
      cases this
    · simp

theorem held_or_searched {e : Env} (w : World) {twin : Item}
    (hit : twin ∈ w.canvas.items) (ht : twin.title = w.heading.title)
    (hq : readable e = true ∨ e.searchFails = false) :
    twin ∈ held e w ∨ e.searchFails = false :=
  hq.imp (fun hr => by simp [held, hr, Canvas.titled, hit, ht]) id

/-- After a 404 a title that is still on Canvas is not created again,
provided the list was read or the search is answered. -/
theorem no_create_after_404_with_twin {id : Nat} {twin : Item}
    (hs : w.heading.stamp = some id)
    (hgone : w.canvas.byId id = none)
    (hi : e.between = .none)
    (hit : twin ∈ w.canvas.items) (ht : twin.title = w.heading.title)
    (hc : c.onDuplicate ≠ .create)
    (hq : readable e = true ∨ e.searchFails = false) :
    Request.post ∉ (push c e w).requests := by
  have hl : Request.post ∉ [Request.list] := by simp
  have key : ∀ reqs, Request.post ∉ reqs →
      Request.post ∉ (sendPut c e w id reqs).requests := by
    intro reqs hr
    unfold sendPut
    simp only [hi, Interference.apply, hgone, after404, hc, ite_false]
    cases hf : holders e w id w.canvas with
    | nil => exact absurd hf (holders_ne_nil hgone hit ht (held_or_searched w hit ht hq))
    | cons t ts =>
      dsimp only
      split
      · exact sendTwinPut_no_post e w (by simp [hr])
      · simp [hr]
  unfold push
  rw [hs]
  dsimp only
  split
  · exact skip_no_post c e w id
  · split
    · dsimp only; split <;> simp
    · unfold update
      have hc' : Request.post ∉ [Request.list] ++ checkRequests w id := by
        unfold checkRequests; split <;> simp [hl]
      split
      · dsimp only
        split
        · exact key _ hc'
        · split
          · exact key _ hc'
          · exact hc'
          · exact hc'
      · exact key _ hl

/-- Under skip, nothing on Canvas changes when the heading's own item is
gone and its title is held by another: that one is somebody else's. -/
theorem lost_item_leaves_twin {id : Nat} {twin : Item}
    (hs : w.heading.stamp = some id)
    (hgone : w.canvas.byId id = none)
    (hi : e.between = .none)
    (hit : twin ∈ w.canvas.items) (ht : twin.title = w.heading.title)
    (hc : c.onDuplicate = .skip)
    (hq : readable e = true ∨ e.searchFails = false) :
    (push c e w).world.canvas = w.canvas := by
  have key : ∀ reqs, (sendPut c e w id reqs).world.canvas = w.canvas := by
    intro reqs
    unfold sendPut
    simp only [hi, Interference.apply, hgone, after404, hc]
    cases hf : holders e w id w.canvas with
    | nil => exact absurd hf (holders_ne_nil hgone hit ht (held_or_searched w hit ht hq))
    | cons t ts => simp
  have hn : newer e w id = none := by
    unfold newer
    split
    · rfl
    · simp [hgone]
  unfold push
  rw [hs]
  dsimp only
  split
  · unfold skip backfill; split
    · rfl
    · split
      · split <;> rfl
      · rfl
  · split
    · rfl
    · unfold update
      split
      · simp only [hn]; exact key _
      · exact key _

end Creates

/-! ## 3. Conflicts (PUSH-16, PUSH-20, PUSH-24) -/

/-- Under skip, an item Canvas changed after the baseline is left as it
is.  Needed: detection on, a baseline, a check that is answered, and
nobody editing between that check and the PUT.  (That last one is not a
hypothesis here because nothing is sent: an edit made at that moment
would survive too.  It matters for edits made after the check says
yes; see `race_loses_the_edit`.) -/
theorem skip_keeps_newer_item (c : Config) (e : Env) (w : World)
    {id b : Nat} {it : Item}
    (hs : w.heading.stamp = some id)
    (hf : w.canvas.byId id = some it)
    (hb : w.baseline = some b) (hnew : b < it.updated)
    (hdet : c.detect = true) (hskip : c.onConflict = .skip)
    (hread : e.checkFails = false) :
    (push c e w).world.canvas = w.canvas ∧
      ∀ r ∈ (push c e w).requests, r.isWrite = false := by
  have hl : ∀ r ∈ [Request.list], r.isWrite = false := by
    simp [Request.isWrite]
  unfold push
  rw [hs]
  dsimp only
  split
  · simp only [skip, unlisted, hf, Option.isNone_some, Bool.and_false,
      Bool.false_eq_true, ite_false]
    refine ⟨?_, hl⟩
    unfold backfill
    split
    · split <;> rfl
    · rfl
  · split
    · refine ⟨rfl, ?_⟩
      dsimp only
      split
      · simp [Request.isWrite]
      · exact hl
    · have hn : newer e w id = some it := by
        simp [newer, hb, hread, hf, hnew]
      simp only [update, hdet, ite_true, hn, hskip]
      refine ⟨trivial, ?_⟩
      intro r hr
      rcases List.mem_append.1 hr with h | h
      · exact hl r h
      · unfold checkRequests at h
        split at h <;> simp_all [Request.isWrite]

/-! ## 4. What "synced" means (PUSH-02, PUSH-34) -/

/-- The heading's stamp names an item holding exactly the heading's
content, and the heading's baseline and hash say so. -/
structure Agrees (w : World) : Prop where
  item : ∃ id t, w.canvas.byId id =
      some ⟨id, w.heading.title, w.heading.body, t⟩ ∧
    w.heading.stamp = some id ∧ w.heading.base = some t
  hash : w.heading.hash = some (w.heading.title, w.heading.body)

theorem stampFrom_agrees {w : World} {cv : Canvas} {id t : Nat}
    (h : cv.byId id = some ⟨id, w.heading.title, w.heading.body, t⟩) :
    Agrees (w.stampFrom cv ⟨id, w.heading.title, w.heading.body, t⟩) :=
  ⟨⟨id, t, h, rfl, rfl⟩, rfl⟩

/-- No item but the stamped one carries the heading's title. -/
def NoStranger (w : World) : Prop :=
  ∀ it ∈ w.canvas.items, it.title = w.heading.title →
    w.heading.stamp = some it.id

/-- What a timeout may be for "synced" to be believed.  A create must be
told from what was there before: by the snapshot, or because no other
item carries the title.  An update that was lost must not coincide with
somebody else's edit of the same item, which is then taken for it. -/
def Trusted (e : Env) (w : World) : Prop :=
  e.fault = .ok ∨ ((readable e = true ∨ NoStranger w) ∧
    (e.fault = .timeoutLost → ∀ t b, e.between ≠ .edit t b))

/-- Every item of `cv` under the heading's title was known before. -/
def AllKnown (e : Env) (w : World) (cv : Canvas) : Prop :=
  ∀ x ∈ cv.items, x.title = w.heading.title → x.id ∈ known e w

theorem known_of_readable {e : Env} {w : World} (hr : readable e = true) :
    AllKnown e w w.canvas := by
  intro x hx ht
  simp only [known, held, hr, ite_true, Canvas.titled, List.mem_map,
    List.mem_filter]
  exact ⟨x, ⟨hx, by simp [ht]⟩, rfl⟩

theorem Trusted.unstamped {e : Env} {w : World} (ht : Trusted e w)
    (hs : w.heading.stamp = none) :
    e.fault = .ok ∨ AllKnown e w w.canvas := by
  rcases ht with h | ⟨h | h, _⟩
  · exact .inl h
  · exact .inr (known_of_readable h)
  · refine .inr fun x hx hxt => ?_
    have := h x hx hxt
    rw [hs] at this; contradiction

/-- What must hold when a write to item `id` times out. -/
def TrustedFor (e : Env) (w : World) (id : Nat) : Prop :=
  e.fault = .ok ∨
    ((readable e = true ∨
      ∀ x ∈ w.canvas.items, x.title = w.heading.title → x.id = id) ∧
    (e.fault = .timeoutLost → ∀ t b, e.between ≠ .edit t b))

theorem Trusted.stamped {e : Env} {w : World} {id : Nat} (ht : Trusted e w)
    (hs : w.heading.stamp = some id) : TrustedFor e w id := by
  rcases ht with h | ⟨h, hb⟩
  · exact .inl h
  · refine .inr ⟨h.imp (fun h => h) fun hn x hx hxt => ?_, hb⟩
    have := hn x hx hxt
    rw [hs] at this
    exact (Option.some.inj this).symm

theorem search_mem {e : Env} {cv : Canvas} {t : Nat} {x : Item}
    (hs : search e cv t = some x) : x ∈ cv.items ∧ x.title = t := by
  unfold search at hs
  split at hs
  · contradiction
  · exact ⟨List.mem_of_find?_eq_some hs, by simpa using List.find?_some hs⟩

/-- Somebody touching item `id` leaves every other item as it was. -/
theorem Interference.keeps {cv : Canvas} {i : Interference} {id : Nat}
    {x : Item} (hx : x ∈ cv.items) (hne : x.id ≠ id) :
    x ∈ (i.apply id cv).items := by
  cases i with
  | none => exact hx
  | edit t b =>
    simp only [Interference.apply, Canvas.set, List.mem_map]
    exact ⟨x, hx, by simp [hne]⟩
  | delete =>
    simp only [Interference.apply, Canvas.remove, List.mem_filter]
    exact ⟨hx, by simp [hne]⟩

theorem holders_mem {e : Env} {w : World} {id : Nat} {i : Interference}
    {x : Item} (hx : x ∈ holders e w id (i.apply id w.canvas)) :
    x ∈ (i.apply id w.canvas).items := by
  unfold holders at hx
  rcases List.mem_append.mp hx with h | h
  · obtain ⟨hh, hne⟩ := List.mem_filter.mp h
    refine Interference.keeps ?_ (by simpa using hne)
    unfold held at hh
    split at hh
    · exact (List.mem_filter.mp hh).1
    · cases hh
  · cases hs : search e (i.apply id w.canvas) w.heading.title with
    | none => simp [hs] at h
    | some y =>
      simp only [hs] at h
      split at h
      · cases h
      · rw [List.mem_singleton] at h
        subst h
        exact (search_mem hs).1

/-- Once item `id` is gone, whoever still carries the title was known. -/
theorem TrustedFor.post {e : Env} {w : World} {id : Nat}
    (ht : TrustedFor e w id)
    (hf : (e.between.apply id w.canvas).byId id = none) :
    e.fault = .ok ∨ AllKnown e w (e.between.apply id w.canvas) := by
  rcases ht with h | ⟨hr, _⟩
  · exact .inl h
  · refine .inr fun x hx hxt => ?_
    have hne : x.id ≠ id := by
      simp only [Canvas.byId, List.find?_eq_none] at hf
      simpa using hf x hx
    have hm : x ∈ w.canvas.items := by
      cases hb : e.between with
      | none => rw [hb] at hx; exact hx
      | edit t b =>
        rw [hb] at hx
        simp only [Interference.apply, Canvas.set, List.mem_map] at hx
        obtain ⟨y, hy, rfl⟩ := hx
        by_cases h : y.id = id
        · simp [h] at hne
        · simpa [h] using hy
      | delete =>
        rw [hb] at hx
        simp only [Interference.apply, Canvas.remove, List.mem_filter] at hx
        exact hx.1
    rcases hr with hr | hr
    · exact known_of_readable hr x hm hxt
    · exact absurd (hr x hm hxt) hne

theorem sendPost_agrees {e : Env} {w : World} {cv : Canvas}
    {reqs : List Request} (hok : cv.Ok)
    (ht : e.fault = .ok ∨ AllKnown e w cv)
    (ho : (sendPost e w cv reqs).outcome = .synced) :
    Agrees (sendPost e w cv reqs).world := by
  unfold sendPost at ho ⊢
  cases h : e.fault with
  | ok =>
    simp only
    exact stampFrom_agrees (Canvas.byId_add_new hok ..)
  | timeoutLanded =>
    have hk : AllKnown e w cv := ht.resolve_left (by simp [h])
    simp only [h, afterTimeout] at ho ⊢
    split at ho
    · rename_i x hx
      split at ho
      · simp at ho
      · rename_i hn
        obtain ⟨hm, hxt⟩ := search_mem hx
        simp only [Canvas.add, List.mem_append, List.mem_singleton] at hm
        rcases hm with hm | rfl
        · exact absurd (hk x hm hxt) hn
        · simp only [hn, ite_false]
          exact stampFrom_agrees (Canvas.byId_add_new hok ..)
    · simp at ho
  | timeoutLost =>
    have hk : AllKnown e w cv := ht.resolve_left (by simp [h])
    simp only [h, afterTimeout] at ho
    split at ho
    · rename_i x hx
      obtain ⟨hm, hxt⟩ := search_mem hx
      simp [hk x hm hxt] at ho
    · simp at ho

theorem sendTwinPut_agrees {e : Env} {w : World} {cv : Canvas} {tw : Item}
    {reqs : List Request} (hm : tw ∈ cv.items)
    (ho : (sendTwinPut e w cv tw reqs).outcome = .synced) :
    Agrees (sendTwinPut e w cv tw reqs).world := by
  have : ∃ y, cv.byId tw.id = some y := by
    cases hy : cv.byId tw.id with
    | some y => exact ⟨y, rfl⟩
    | none =>
      simp only [Canvas.byId, List.find?_eq_none] at hy
      exact absurd (hy tw hm) (by simp)
  obtain ⟨y, hy⟩ := this
  unfold sendTwinPut at ho ⊢
  cases h : e.fault <;> simp only [h] at ho ⊢
  · exact stampFrom_agrees (Canvas.byId_set_self hy)
  · simp at ho
  · simp at ho

/-- An update that landed is found under its own id; one that was lost
leaves the item no newer than it was, unless somebody edited it. -/
theorem afterPutTimeout_agrees {c : Config} {e : Env} {w : World} {id : Nat}
    {cv : Canvas} {reqs : List Request}
    (hc : (∃ t, cv.byId id =
        some ⟨id, w.heading.title, w.heading.body, t⟩) ∨ cv = w.canvas)
    (ho : (afterPutTimeout c e w id cv reqs).outcome = .synced) :
    Agrees (afterPutTimeout c e w id cv reqs).world := by
  unfold afterPutTimeout at ho ⊢
  cases hb : before c e w id with
  | none => simp [hb] at ho
  | some b =>
    simp only [hb] at ho ⊢
    cases hr : e.checkFails with
    | true => simp [hr] at ho
    | false =>
      simp only [hr, Bool.false_eq_true, ite_false] at ho ⊢
      rcases hc with ⟨t, ht⟩ | rfl
      · simp only [ht] at ho ⊢
        split at ho
        · rename_i hlt
          simp only [hlt, ite_true]
          exact stampFrom_agrees ht
        · simp at ho
      · exfalso
        unfold before at hb
        split at hb
        · cases hf : w.canvas.byId id with
          | none => simp [hf] at hb
          | some it =>
            simp only [hf, Option.map_some, Option.some.injEq] at hb
            subst hb
            simp [hf] at ho
        · contradiction

theorem sendPut_agrees {c : Config} {e : Env} {w : World} {id : Nat}
    {reqs : List Request} (hok : w.canvas.Ok)
    (ht : TrustedFor e w id)
    (ho : (sendPut c e w id reqs).outcome = .synced) :
    Agrees (sendPut c e w id reqs).world := by
  have hok' := Interference.apply_ok hok e.between id
  have hpost := ht.post
  have hmem := fun x => @holders_mem e w id e.between x
  have hlost : e.fault = .timeoutLost →
      e.between.apply id w.canvas = w.canvas ∨
        (e.between.apply id w.canvas).byId id = none := by
    intro hl
    rcases ht with h | ⟨_, h⟩
    · rw [h] at hl; contradiction
    · cases hb : e.between with
      | none => exact .inl rfl
      | edit t b => exact absurd hb (h hl t b)
      | delete => exact .inr (Canvas.byId_remove_self ..)
  unfold sendPut at ho ⊢
  dsimp only at ho ⊢
  generalize e.between.apply id w.canvas = cv at *
  cases hf : cv.byId id with
  | none =>
    simp only [hf] at ho ⊢
    have hp := hpost hf
    unfold after404 at ho ⊢
    split at ho
    · rename_i hc
      simp only [hc, ite_true]
      exact sendPost_agrees hok' hp ho
    · rename_i hc
      simp only [hc, ite_false]
      dsimp only at ho ⊢
      cases hs : holders e w id cv with
      | nil =>
        simp only [hs] at ho ⊢
        exact sendPost_agrees hok' hp ho
      | cons t ts =>
        simp only [hs] at ho ⊢
        split at ho
        · rename_i hc
          simp only [hc, and_self, ite_true]
          exact sendTwinPut_agrees (hmem t (by simp [hs])) ho
        · simp at ho
  | some it =>
    simp only [hf] at ho ⊢
    cases h : e.fault with
    | ok =>
      simp only
      exact stampFrom_agrees (Canvas.byId_set_self hf)
    | timeoutLanded =>
      simp only [h] at ho ⊢
      exact afterPutTimeout_agrees (.inl ⟨_, Canvas.byId_set_self hf⟩) ho
    | timeoutLost =>
      simp only [h] at ho ⊢
      refine afterPutTimeout_agrees (.inr ?_) ho
      exact (hlost h).resolve_right (by simp [hf])

/-- An update that was lost, with nobody else touching the item, is
never reported as sent, whatever the titles on Canvas. -/
theorem lost_put_is_not_synced (c : Config) (e : Env) (w : World)
    {id : Nat} {it : Item} {reqs : List Request}
    (hf : w.canvas.byId id = some it)
    (hb : e.between = .none) (hl : e.fault = .timeoutLost) :
    (sendPut c e w id reqs).outcome = .failed ∧
      (sendPut c e w id reqs).world = w := by
  simp only [sendPut, hb, Interference.apply, hf, hl, afterPutTimeout]
  unfold before
  split
  · rename_i hx
    split at hx
    · simp [hf] at hx
    · exact ⟨rfl, rfl⟩
  · rename_i b hx
    split at hx
    · simp only [hf, Option.map_some, Option.some.injEq] at hx
      subst hx
      cases e.checkFails <;> simp
    · contradiction

theorem update_agrees {c : Config} {e : Env} {w : World} {id : Nat}
    {reqs : List Request} (hok : w.canvas.Ok)
    (ht : TrustedFor e w id)
    (ho : (update c e w id reqs).outcome = .synced) :
    Agrees (update c e w id reqs).world := by
  unfold update at ho ⊢
  split at ho
  · rename_i hd
    simp only [hd, ite_true]
    dsimp only at ho ⊢
    cases hn : newer e w id with
    | none => simp only [hn] at ho ⊢; exact sendPut_agrees hok ht ho
    | some it =>
      cases hc : c.onConflict <;> simp only [hn, hc] at ho ⊢
      · exact sendPut_agrees hok ht ho
      · simp at ho
      · simp at ho
  · rename_i hd
    simp only [hd]
    exact sendPut_agrees hok ht ho

/-- An item is adopted only out of a list that was read. -/
theorem adopt_trusted {c : Config} {e : Env} {w : World} {x : Item}
    (hh : heldBack c e = false) (hc : c.onDuplicate = .adopt)
    (hb : e.fault = .timeoutLost → ∀ t b, e.between ≠ .edit t b) :
    TrustedFor e (w.adopt x) x.id := by
  refine .inr ⟨.inl ?_, hb⟩
  simpa [heldBack, hc] using hh

theorem Trusted.edits {e : Env} {w : World} (ht : Trusted e w) :
    e.fault = .timeoutLost → ∀ t b, e.between ≠ .edit t b := by
  intro hl
  rcases ht with h | ⟨_, h⟩
  · rw [h] at hl; contradiction
  · exact h hl

theorem create_agrees {c : Config} {e : Env} {w : World}
    {reqs : List Request} (hok : w.canvas.Ok)
    (hp : e.fault = .ok ∨ AllKnown e w w.canvas)
    (hb : e.fault = .timeoutLost → ∀ t b, e.between ≠ .edit t b)
    (ho : (create c e w reqs).outcome = .synced) :
    Agrees (create c e w reqs).world := by
  have post := @sendPost_agrees e w w.canvas reqs hok hp
  unfold create at ho ⊢
  revert ho
  cases hhb : heldBack c e with
  | true => intro ho; simp at ho
  | false =>
    simp only [Bool.false_eq_true, ite_false]
    have adopted : c.onDuplicate = .adopt → ∀ x,
        (update c e (w.adopt x) x.id reqs).outcome = .synced →
        Agrees (update c e (w.adopt x) x.id reqs).world := fun hc x h =>
      update_agrees (w := w.adopt x) hok (adopt_trusted hhb hc hb) h
    cases held e w with
    | nil => exact post
    | cons x xs =>
      cases xs <;> cases hc : c.onDuplicate <;>
        first | exact post | exact adopted hc x | (intro ho; simp at ho)

theorem preview_ne_synced (c : Config) (e : Env) (w : World) :
    preview c e w ≠ .synced := by
  unfold preview; split
  · split
    · simp
    · split <;> simp
  · split
    · simp
    · split <;> simp

theorem skip_ne_synced (c : Config) (e : Env) (w : World) (id : Nat) :
    (skip c e w id).outcome ≠ .synced := by
  unfold skip; split
  · cases e.checkFails <;> simp
  · simp

/-- When a push reports `synced`, the heading's stamp names an item with
exactly the heading's title and body.  Two things must not happen when
a write times out (`Trusted`): a create whose title others already
carry with the snapshot unread, and an update that is lost just as
somebody else edits the item. -/
theorem synced_means_agreement (c : Config) (e : Env) (w : World)
    (hok : w.canvas.Ok) (ht : Trusted e w)
    (ho : (push c e w).outcome = .synced) :
    Agrees (push c e w).world := by
  unfold push at ho ⊢
  dsimp only at ho ⊢
  cases hs : w.heading.stamp with
  | some id =>
    simp only [hs] at ho ⊢
    by_cases hu : (w.heading.unchanged && !drifted c e w id) = true
    · simp only [hu, ite_true] at ho
      exact absurd ho (skip_ne_synced c e w id)
    · by_cases hd : c.dryRun = true
      · simp only [hu, hd, ite_true] at ho
        exact absurd ho (preview_ne_synced c e w)
      · simp only [hu, hd] at ho ⊢
        exact update_agrees hok (ht.stamped hs) ho
  | none =>
    simp only [hs] at ho ⊢
    by_cases hd : c.dryRun = true
    · simp only [hd, ite_true] at ho
      exact absurd ho (preview_ne_synced c e w)
    · simp only [hd] at ho ⊢
      exact create_agrees hok (ht.unstamped hs) ht.edits ho

/-! ## 5. Many pushes, and what "unchanged" means (PUSH-15, PUSH-16)

A single skip proves nothing about Canvas; what makes it honest is an
invariant every step keeps. -/

/-- A heading that carries a hash carries a baseline, and an item not
changed since that baseline holds what was hashed. -/
structure Honest (w : World) : Prop where
  ok : w.canvas.Ok
  base_past : ∀ b, w.heading.base = some b → b < w.canvas.clock
  hashed : ∀ p, w.heading.hash = some p → ∃ b, w.heading.base = some b ∧
    ∀ id it, w.heading.stamp = some id → w.canvas.byId id = some it →
      it.updated ≤ b → (it.title, it.body) = p

/-- What can happen between two syncs, and a sync. -/
inductive Step : World → World → Prop
  | writeOrg (w : World) (t b : Nat) :
      Step w { w with heading := { w.heading with title := t, body := b } }
  | editCanvas (w : World) (id t b : Nat) :
      Step w { w with canvas := w.canvas.set id t b }
  | createOnCanvas (w : World) (t b : Nat) :
      Step w { w with canvas := w.canvas.add t b }
  | deleteOnCanvas (w : World) (id : Nat) :
      Step w { w with canvas := w.canvas.remove id }
  | sync (c : Config) (e : Env) (w : World) (ht : Trusted e w) :
      Step w (push c e w).world

inductive Steps : World → World → Prop
  | refl (w : World) : Steps w w
  | tail {a b c : World} : Steps a b → Step b c → Steps a c

theorem Honest.canvas_set {w : World} (h : Honest w) (i t b : Nat) :
    Honest { w with canvas := w.canvas.set i t b } := by
  refine ⟨h.ok.set .., ?_, ?_⟩
  · intro x hx
    have := h.base_past x hx
    simp only [Canvas.set]; omega
  · intro p hp
    obtain ⟨x, hx, hall⟩ := h.hashed p hp
    refine ⟨x, hx, fun id it hs hf hle => ?_⟩
    simp only [Canvas.byId_set] at hf
    cases hg : w.canvas.byId id with
    | none => rw [hg] at hf; simp at hf
    | some y =>
      rw [hg] at hf
      simp only [Option.map_some, Option.some.injEq] at hf
      split at hf
      · subst hf
        have := h.base_past x hx
        simp only at hle; omega
      · subst hf; exact hall id y hs hg hle

theorem Honest.canvas_remove {w : World} (h : Honest w) (i : Nat) :
    Honest { w with canvas := w.canvas.remove i } := by
  refine ⟨h.ok.remove .., ?_, ?_⟩
  · intro x hx
    have := h.base_past x hx
    simp only [Canvas.remove]; omega
  · intro p hp
    obtain ⟨x, hx, hall⟩ := h.hashed p hp
    refine ⟨x, hx, fun id it hs hf hle => ?_⟩
    by_cases hi : id = i
    · subst hi; simp [Canvas.byId_remove_self] at hf
    · rw [Canvas.byId_remove_ne _ hi] at hf
      exact hall id it hs hf hle

theorem Honest.canvas_add {w : World} (h : Honest w) (t b : Nat) :
    Honest { w with canvas := w.canvas.add t b } := by
  refine ⟨h.ok.add .., ?_, ?_⟩
  · intro x hx
    have := h.base_past x hx
    simp only [Canvas.add]; omega
  · intro p hp
    obtain ⟨x, hx, hall⟩ := h.hashed p hp
    refine ⟨x, hx, fun id it hs hf hle => ?_⟩
    simp only [Canvas.byId, Canvas.add, List.find?_append] at hf
    cases hg : w.canvas.items.find? (fun it => it.id == id) with
    | some y =>
      rw [hg] at hf
      simp only [Option.some_or, Option.some.injEq] at hf
      subst hf; exact hall id y hs hg hle
    | none =>
      rw [hg] at hf
      simp only [Option.none_or] at hf
      have hm := List.mem_of_find?_eq_some hf
      simp only [List.mem_singleton] at hm
      have := h.base_past x hx
      subst hm
      simp only at hle; omega

theorem Honest.interference {w : World} (h : Honest w) (i : Interference)
    (id : Nat) : Honest { w with canvas := i.apply id w.canvas } := by
  cases i
  · exact h
  · exact h.canvas_set ..
  · exact h.canvas_remove ..

theorem Honest.of_agrees {w : World} (hok : w.canvas.Ok) (h : Agrees w) :
    Honest w := by
  obtain ⟨⟨id, t, hf, hs, hb⟩, hh⟩ := h
  refine ⟨hok, ?_, ?_⟩
  · intro b hb'
    rw [hb] at hb'; cases hb'
    exact hok.times _ (Canvas.byId_mem hf)
  · intro p hp
    rw [hh] at hp; cases hp
    refine ⟨t, hb, fun id' it hs' hf' _ => ?_⟩
    rw [hs] at hs'; cases hs'
    rw [hf] at hf'; cases hf'
    rfl

/-- A heading with no hash has nothing to be wrong about. -/
theorem Honest.of_no_hash {w : World} (hok : w.canvas.Ok)
    (hb : ∀ b, w.heading.base = some b → b < w.canvas.clock)
    (hh : w.heading.hash = none) : Honest w :=
  ⟨hok, hb, by simp [hh]⟩

theorem Honest.adopt {w : World} (h : Honest w) {it : Item}
    (hm : it ∈ w.canvas.items) : Honest (w.adopt it) :=
  .of_no_hash h.ok
    (by intro b hb; simp only [World.adopt, Option.some.injEq] at hb
        subst hb; exact h.ok.times it hm) rfl

/-! Every way a push can end keeps the invariant: `synced` through
`Agrees`, the others because they touch Canvas alone or drop the hash. -/

theorem Honest.sendPost {e : Env} {w : World} {cv : Canvas}
    {reqs : List Request} (h : Honest { w with canvas := cv })
    (ht : e.fault = .ok ∨ AllKnown e w cv) :
    Honest (sendPost e w cv reqs).world := by
  have hs := @sendPost_agrees e w cv reqs h.ok ht
  have ha := h.canvas_add w.heading.title w.heading.body
  revert hs
  unfold PushModel.sendPost
  cases hf : e.fault with
  | ok => simp only; exact fun hs => .of_agrees ha.ok (hs trivial)
  | timeoutLanded =>
    simp only [afterTimeout]
    split
    · split
      · exact fun _ => ha
      · exact fun hs => .of_agrees ha.ok (hs rfl)
    · exact fun _ => ha
  | timeoutLost =>
    simp only [afterTimeout]
    split
    · split
      · exact fun _ => h
      · exact fun hs => .of_agrees h.ok (hs rfl)
    · exact fun _ => h

theorem Honest.sendTwinPut {e : Env} {w : World} {cv : Canvas} {tw : Item}
    {reqs : List Request} (h : Honest { w with canvas := cv })
    (hm : tw ∈ cv.items) :
    Honest (sendTwinPut e w cv tw reqs).world := by
  have hs := @sendTwinPut_agrees e w cv tw reqs hm
  have ha := h.canvas_set tw.id w.heading.title w.heading.body
  revert hs
  unfold PushModel.sendTwinPut
  cases e.fault
  · exact fun hs => .of_agrees ha.ok (hs rfl)
  · exact fun _ => ha
  · exact fun _ => h

theorem Honest.afterPutTimeout {c : Config} {e : Env} {w : World} {id : Nat}
    {cv : Canvas} {reqs : List Request} (h : Honest { w with canvas := cv })
    (hs : (afterPutTimeout c e w id cv reqs).outcome = .synced →
      Agrees (afterPutTimeout c e w id cv reqs).world) :
    Honest (afterPutTimeout c e w id cv reqs).world := by
  revert hs
  unfold PushModel.afterPutTimeout
  split
  · exact fun _ => h
  · dsimp only
    split
    · split
      · exact fun hs => .of_agrees h.ok (hs rfl)
      · exact fun _ => h
    · exact fun _ => h

theorem Honest.sendPut {c : Config} {e : Env} {w : World} {id : Nat}
    {reqs : List Request} (h : Honest w)
    (ht : TrustedFor e w id) :
    Honest (sendPut c e w id reqs).world := by
  have hs := @sendPut_agrees c e w id reqs h.ok ht
  have hpost := ht.post
  have hmem := fun x => @holders_mem e w id e.between x
  have hi := h.interference e.between id
  revert hs
  unfold PushModel.sendPut
  dsimp only
  generalize e.between.apply id w.canvas = cv at *
  cases hf : cv.byId id with
  | none =>
    intro _
    have hp := hpost hf
    dsimp only
    unfold after404
    split
    · exact hi.sendPost hp
    · dsimp only
      cases hq : holders e w id cv with
      | nil => exact hi.sendPost hp
      | cons t ts =>
        dsimp only
        split
        · exact hi.sendTwinPut (hmem t (by simp [hq]))
        · exact hi
  | some it =>
    have ha := hi.canvas_set id w.heading.title w.heading.body
    dsimp only
    cases hl : e.fault with
    | ok => simp only; exact fun hs => .of_agrees ha.ok (hs trivial)
    | timeoutLanded => exact fun hs => Honest.afterPutTimeout (w := w) ha hs
    | timeoutLost => exact fun hs => Honest.afterPutTimeout (w := w) hi hs

theorem Honest.update {c : Config} {e : Env} {w : World} {id : Nat}
    {reqs : List Request} (h : Honest w)
    (ht : TrustedFor e w id) :
    Honest (update c e w id reqs).world := by
  unfold PushModel.update
  split
  · dsimp only
    cases hn : newer e w id with
    | none => exact h.sendPut ht
    | some it =>
      cases c.onConflict
      · exact h.sendPut ht
      · have hm : it ∈ w.canvas.items := by
          unfold newer at hn
          split at hn
          · contradiction
          · split at hn
            · contradiction
            · split at hn
              · rename_i hb
                split at hn
                · cases hn; exact Canvas.byId_mem hb
                · contradiction
              · contradiction
        refine .of_no_hash h.ok ?_ rfl
        intro b hb
        simp only [World.pull, Option.some.injEq] at hb
        subst hb; exact h.ok.times it hm
      · exact h
  · exact h.sendPut ht

theorem Honest.create {c : Config} {e : Env} {w : World}
    {reqs : List Request} (h : Honest w)
    (ht : e.fault = .ok ∨ AllKnown e w w.canvas)
    (hb : e.fault = .timeoutLost → ∀ t b, e.between ≠ .edit t b) :
    Honest (create c e w reqs).world := by
  have post : Honest (PushModel.sendPost e w w.canvas reqs).world :=
    Honest.sendPost h ht
  unfold PushModel.create
  cases hhb : heldBack c e with
  | true => exact h
  | false =>
    simp only [Bool.false_eq_true, ite_false]
    cases hh : held e w with
    | nil => exact post
    | cons x xs =>
      have hm : x ∈ w.canvas.items := by
        have : x ∈ held e w := by rw [hh]; simp
        unfold held at this
        split at this
        · simp only [Canvas.titled, List.mem_filter] at this; exact this.1
        · simp at this
      have adopted : c.onDuplicate = .adopt →
          Honest (PushModel.update c e (w.adopt x) x.id reqs).world :=
        fun hc => (h.adopt hm).update (adopt_trusted hhb hc hb)
      cases xs <;> cases hc : c.onDuplicate <;>
        first | exact post | exact adopted hc | exact h

theorem Honest.backfill {c : Config} {e : Env} {w : World} {id : Nat}
    (h : Honest w) :
    Honest (backfill c e w id) := by
  unfold PushModel.backfill
  split
  · rename_i hc
    split
    · rename_i it hf
      -- Only a heading with no baseline is filled in, and an honest one
      -- with no baseline has no hash.
      have hn : w.heading.base = none := by
        simp only [Bool.and_eq_true, Option.isNone_iff_eq_none] at hc
        exact hc.2
      refine .of_no_hash h.ok ?_ ?_
      · intro b hb
        simp only [Option.some.injEq] at hb
        subst hb; exact h.ok.times it (Canvas.byId_mem hf)
      · cases hh : w.heading.hash with
        | none => rfl
        | some p =>
          obtain ⟨b, hb, _⟩ := h.hashed p hh
          rw [hn] at hb; contradiction
    · exact h
  · exact h

theorem Honest.skip {c : Config} {e : Env} {w : World} {id : Nat}
    (h : Honest w) : Honest (skip c e w id).world := by
  unfold PushModel.skip
  split
  · exact h
  · exact h.backfill

theorem Honest.push {c : Config} {e : Env} {w : World} (h : Honest w)
    (ht : Trusted e w) : Honest (push c e w).world := by
  unfold PushModel.push
  dsimp only
  split
  · rename_i id hs
    split
    · exact h.skip
    · split
      · exact h
      · exact h.update (ht.stamped hs)
  · rename_i hs
    split
    · exact h
    · exact h.create (ht.unstamped hs) ht.edits

theorem Honest.step {a b : World} (h : Honest a) (s : Step a b) :
    Honest b := by
  cases s with
  | writeOrg t b => exact ⟨h.ok, h.base_past, h.hashed⟩
  | editCanvas id t b => exact h.canvas_set ..
  | createOnCanvas t b => exact h.canvas_add ..
  | deleteOnCanvas id => exact h.canvas_remove ..
  | sync c e _ ht => exact h.push ht

theorem Honest.steps {a b : World} (h : Honest a) (s : Steps a b) :
    Honest b := by
  induction s with
  | refl => exact h
  | tail _ s ih => exact ih.step s

/-- A brand-new heading is honest, so the theorems below apply to
everything reachable from one. -/
theorem Honest.fresh {w : World} (hok : w.canvas.Ok)
    (hb : w.heading.base = none) (hh : w.heading.hash = none) : Honest w :=
  .of_no_hash hok (by simp [hb]) hh

theorem afterTimeout_ne_skipped (e : Env) (w : World) (cv : Canvas)
    (reqs : List Request) : (afterTimeout e w cv reqs).outcome ≠ .skipped := by
  unfold afterTimeout; split
  · split <;> simp
  · simp

theorem afterPutTimeout_ne_skipped (c : Config) (e : Env) (w : World)
    (id : Nat) (cv : Canvas) (reqs : List Request) :
    (afterPutTimeout c e w id cv reqs).outcome ≠ .skipped := by
  unfold afterPutTimeout; split
  · simp
  · dsimp only; split
    · split <;> simp
    · simp

theorem sendPost_ne_skipped (e : Env) (w : World) (cv : Canvas)
    (reqs : List Request) : (sendPost e w cv reqs).outcome ≠ .skipped := by
  unfold sendPost
  cases e.fault <;> simp [afterTimeout_ne_skipped]

theorem sendPut_ne_skipped (c : Config) (e : Env) (w : World) (id : Nat)
    (reqs : List Request) : (sendPut c e w id reqs).outcome ≠ .skipped := by
  unfold sendPut
  dsimp only
  split
  · unfold after404
    split
    · exact sendPost_ne_skipped _ _ _ _
    · dsimp only
      split
      · exact sendPost_ne_skipped _ _ _ _
      · split
        · unfold sendTwinPut; cases e.fault <;> simp
        · simp
  · cases e.fault <;> simp [afterPutTimeout_ne_skipped]

theorem update_ne_skipped (c : Config) (e : Env) (w : World) (id : Nat)
    (reqs : List Request) : (update c e w id reqs).outcome ≠ .skipped := by
  unfold update
  split
  · dsimp only
    split
    · exact sendPut_ne_skipped _ _ _ _ _
    · split
      · exact sendPut_ne_skipped _ _ _ _ _
      · simp
      · simp
  · exact sendPut_ne_skipped _ _ _ _ _

theorem create_ne_skipped (c : Config) (e : Env) (w : World)
    (reqs : List Request) : (create c e w reqs).outcome ≠ .skipped := by
  unfold create
  split
  · simp
  · split
    · exact sendPost_ne_skipped _ _ _ _
    · exact sendPost_ne_skipped _ _ _ _
    · exact update_ne_skipped _ _ _ _ _
    · simp

theorem preview_ne_skipped (c : Config) (e : Env) (w : World) :
    preview c e w ≠ .skipped := by
  unfold preview; split
  · split
    · simp
    · split <;> simp
  · split
    · simp
    · split <;> simp

/-- After any history of Org edits, Canvas edits, creates, deletes and
syncs (with any of the model's faults but the untrusted timeouts), a
heading skipped as unchanged really does match its item on Canvas, if
detection is on, the snapshot was read and the item still exists. -/
theorem skipped_means_agreement {w₀ w : World} (h₀ : Honest w₀)
    (hist : Steps w₀ w) (c : Config) (e : Env) {id : Nat} {it : Item}
    (ho : (push c e w).outcome = .skipped)
    (hdet : c.detect = true) (hr : readable e = true)
    (hs : w.heading.stamp = some id) (hf : w.canvas.byId id = some it) :
    it.title = w.heading.title ∧ it.body = w.heading.body := by
  have h := h₀.steps hist
  unfold push at ho
  simp only [hs] at ho
  split at ho
  · rename_i hc
    simp only [Bool.and_eq_true, Bool.not_eq_true', Heading.unchanged,
      beq_iff_eq] at hc
    obtain ⟨hh, hd⟩ := hc
    obtain ⟨b, hb, hall⟩ := h.hashed _ hh
    simp only [drifted, hdet, hr, hf, World.baseline, hb, Option.some_or,
      Bool.true_and, decide_eq_false_iff_not, Nat.not_lt] at hd
    have := hall id it hs hf hd
    simpa using this
  · split at ho
    · exact absurd ho (preview_ne_skipped c e w)
    · exact absurd ho (update_ne_skipped _ _ _ _ _)

/-- An unchanged heading whose item the snapshot does not show is said to
be gone, once the item itself says so, and nothing is sent. -/
theorem missing_item_is_named (c : Config) (e : Env) (w : World) {id : Nat}
    (hs : w.heading.stamp = some id)
    (hh : w.heading.hash = some (w.heading.title, w.heading.body))
    (hf : w.canvas.byId id = none)
    (hr : readable e = true) (hread : e.checkFails = false) :
    (push c e w).outcome = .gone ∧ (push c e w).world = w ∧
      ∀ r ∈ (push c e w).requests, r.isWrite = false := by
  simp [push, hs, Heading.unchanged, hh, drifted, hf, skip, unlisted, hr, hread,
    Request.isWrite]

/-- After any such history, an edit made on Canvas between two syncs
survives the second one under skip: whatever the heading says, Canvas
still holds the edit.  Needed: the heading has a baseline, detection is
on, and the conflict check is answered. -/
theorem canvas_edit_survives_skip {w₀ w : World} (h₀ : Honest w₀)
    (hist : Steps w₀ w) (c : Config) (e : Env) {id b : Nat} {it : Item}
    (t' b' : Nat)
    (hs : w.heading.stamp = some id) (hf : w.canvas.byId id = some it)
    (hb : w.heading.base = some b)
    (hdet : c.detect = true) (hskip : c.onConflict = .skip)
    (hread : e.checkFails = false) :
    (push c e { w with canvas := w.canvas.set id t' b' }).world.canvas.byId id
      = some ⟨id, t', b', w.canvas.clock⟩ := by
  have h := h₀.steps hist
  have hf' := Canvas.byId_set_self (t := t') (b := b') hf
  have := skip_keeps_newer_item c e
    { w with canvas := w.canvas.set id t' b' } hs hf'
    (b := b) (by simp [World.baseline, hb]) (h.base_past b hb)
    hdet hskip hread
  rw [this.1]
  exact hf'

end PushModel
