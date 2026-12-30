import PushModel.Theorems

/-! # What happens without each hypothesis

Each theorem runs the model on one concrete world.  The worlds are small
enough to read: titles and bodies are numbers, body 7 is the edit that
gets lost or was never sent.
-/

namespace PushModel.Counterexamples

/-- A batch sync with conflict detection and the default strategies. -/
def batch : Config := ⟨true, .skip, .skip, false⟩

/-- Nothing goes wrong. -/
def calm : Env := ⟨false, false, false, .ok, .none, 5000⟩

/-- Item 1 was last synced at time 100 with title 0 and body 0; the
heading has since been edited to body 1. -/
def edited : World :=
  { canvas := ⟨[⟨1, 0, 0, 100⟩], 10, 1000⟩
    heading := ⟨0, 1, some 1, some 100, some (0, 0)⟩
    header := some 120 }

/-- The same, with body 7 written on Canvas since. -/
def bothEdited : World :=
  { edited with canvas := edited.canvas.set 1 0 7 }

/-- The hypotheses are not vacuous: a calm push of `edited` syncs and
agrees, and the next sync skips it. -/
theorem calm_push_works :
    (push batch calm edited).outcome = .synced ∧
    (push batch calm (push batch calm edited).world).outcome = .skipped ∧
    (push batch calm edited).world.canvas.byId 1 = some ⟨1, 0, 1, 1000⟩ := by
  decide

theorem edited_is_honest : Honest edited := by
  refine ⟨⟨by decide, by decide⟩, ?_, ?_⟩
  · intro b hb; simp only [edited, Option.some.injEq] at hb; subst hb; decide
  · intro p hp
    simp only [edited, Option.some.injEq] at hp; subst hp
    refine ⟨100, rfl, fun id it hs hf _ => ?_⟩
    simp only [edited, Option.some.injEq] at hs; subst hs
    have : edited.canvas.byId 1 = some ⟨1, 0, 0, 100⟩ := by decide
    simp only [edited] at this hf
    rw [this] at hf; cases hf; rfl

/-- And skip does stop when Canvas is newer. -/
theorem skip_stops : (push batch calm bothEdited).outcome = .conflict := by
  decide

/-- `no_create_after_404_with_twin` has something to say: the stamped id
is gone, the title's item is updated and no second one is made. -/
theorem twin_is_updated_after_404 :
    let w := { edited with heading := { edited.heading with stamp := some 4 } }
    let r := push batch calm w
    r.outcome = .synced ∧ r.world.heading.stamp = some 1 ∧
    r.world.canvas.items = [⟨1, 0, 1, 1000⟩] := by
  decide

/-! ## Edits made on Canvas that a push overwrites -/

/-- The race: body 7 written between the check and the PUT is gone, and
the push reports `synced`. -/
theorem race_loses_the_edit :
    let r := push batch { calm with between := .edit 0 7 } edited
    r.outcome = .synced ∧ r.world.canvas.byId 1 = some ⟨1, 0, 1, 1001⟩ := by
  decide

/-- A conflict check that fails lets the PUT through (PUSH-20 says so). -/
theorem failed_check_loses_the_edit :
    let r := push batch { calm with checkFails := true } bothEdited
    r.outcome = .synced ∧ r.world.canvas.byId 1 = some ⟨1, 0, 1, 1001⟩ := by
  decide

/-- So does turning detection off (PUSH-21 says so). -/
theorem no_detection_loses_the_edit :
    let r := push { batch with detect := false } calm bothEdited
    r.outcome = .synced ∧ r.world.canvas.byId 1 = some ⟨1, 0, 1, 1001⟩ := by
  decide

/-- With no baseline there is nothing to compare (PUSH-19 says so). -/
theorem no_baseline_loses_the_edit :
    let w := { bothEdited with
      heading := { bothEdited.heading with base := none }, header := none }
    let r := push batch calm w
    r.outcome = .synced ∧ r.world.canvas.byId 1 = some ⟨1, 0, 1, 1001⟩ := by
  decide

/-- A heading that leans on the file's header can miss an edit made in
the minute the header was rounded up over: here Canvas changed at 1000,
twenty seconds before the header's 1020. -/
theorem header_minute_loses_the_edit :
    let w := { bothEdited with
      heading := { bothEdited.heading with base := none }, header := some 1020 }
    let r := push batch calm w
    r.outcome = .synced ∧ r.world.canvas.byId 1 = some ⟨1, 0, 1, 1001⟩ := by
  decide

/-! ## "Synced" that is not -/

/-- A PUT that times out without landing is recorded as synced, because
the search finds the item that was there all along.  Canvas still holds
body 0, the hash says body 1 was sent, and the next sync, calm, skips
the heading as unchanged. -/
theorem lost_put_is_recorded_as_synced :
    let r := push batch { calm with fault := .timeoutLost } edited
    let again := push batch calm r.world
    r.outcome = .synced ∧
    r.world.canvas.byId 1 = some ⟨1, 0, 0, 100⟩ ∧
    r.world.heading.hash = some (0, 1) ∧
    again.outcome = .skipped ∧
    again.world.canvas.byId 1 = some ⟨1, 0, 0, 100⟩ := by
  decide

/-- That is not one unlucky world.  Whenever the stamped item is found
under the heading's title and somebody has to send the PUT, a lost PUT
is reported as synced and Canvas is left as it was. -/
theorem lost_put_always_lies (c : Config) (e : Env) (w : World)
    {id : Nat} {it x : Item} {reqs : List Request}
    (hf : w.canvas.byId id = some it)
    (hx : search e w.canvas w.heading.title = some x)
    (hb : e.between = .none) (hl : e.fault = .timeoutLost) :
    (sendPut c e w id reqs).outcome = .synced ∧
    (sendPut c e w id reqs).world.canvas = w.canvas ∧
    (sendPut c e w id reqs).world.heading.hash =
      some (w.heading.title, w.heading.body) := by
  simp [sendPut, hb, Interference.apply, hf, hl, afterTimeout, hx,
    World.stampFrom]

/-- The lost PUT also breaks the invariant, so nothing later is owed. -/
theorem lost_put_breaks_honesty :
    ¬ Honest (push batch { calm with fault := .timeoutLost } edited).world := by
  intro h
  obtain ⟨b, hb, hall⟩ := h.hashed (0, 1) (by decide)
  have hb' : b = 100 := by
    have : (push batch { calm with fault := .timeoutLost } edited).world.heading.base
        = some 100 := by decide
    rw [this] at hb; exact (Option.some.inj hb).symm
  subst hb'
  have := hall 1 ⟨1, 0, 0, 100⟩ (by decide) (by decide) (by decide)
  exact absurd this (by decide)

/-- Two items share the title and the heading owns the second.  Even a
PUT that did land moves the stamp to the first after a timeout: item 5
got the content, the heading now names item 1, and the next sync skips. -/
theorem timeout_moves_the_stamp :
    let w : World :=
      { canvas := ⟨[⟨1, 0, 3, 50⟩, ⟨5, 0, 0, 100⟩], 10, 1000⟩
        heading := ⟨0, 1, some 5, some 100, some (0, 0)⟩
        header := some 120 }
    let r := push batch { calm with fault := .timeoutLanded } w
    r.outcome = .synced ∧ r.world.heading.stamp = some 1 ∧
    r.world.canvas.byId 1 = some ⟨1, 0, 3, 50⟩ ∧
    r.world.canvas.byId 5 = some ⟨5, 0, 1, 1000⟩ ∧
    (push batch calm r.world).outcome = .skipped := by
  decide

/-! ## Creates that make a second copy -/

/-- An unstamped heading whose title Canvas already holds. -/
def unstamped : World :=
  { edited with heading := ⟨0, 1, none, none, none⟩ }

/-- With the snapshot read, the duplicate guard stops it. -/
theorem guard_stops : (push batch calm unstamped).outcome = .duplicate := by
  decide

/-- With no readable snapshot nothing is looked up: a second copy. -/
theorem unread_snapshot_creates_a_second_copy :
    let r := push batch { calm with snapshotFails := true } unstamped
    r.outcome = .synced ∧ (r.world.canvas.titled 0).length = 2 := by
  decide

/-- Turning conflict detection off turns the duplicate guard off too,
since both read the one snapshot. -/
theorem no_detection_creates_a_second_copy :
    let r := push { batch with detect := false } calm unstamped
    r.outcome = .synced ∧ (r.world.canvas.titled 0).length = 2 := by
  decide

/-- After a 404, a search that fails counts as one that found nothing. -/
theorem failed_search_creates_a_second_copy :
    let w := { edited with heading := { edited.heading with stamp := some 4 } }
    let r := push batch { calm with searchFails := true } w
    r.outcome = .synced ∧ (r.world.canvas.titled 0).length = 2 := by
  decide

/-! ## "Unchanged" that is not -/

/-- The snapshot was read and shows the item gone, and the heading is
still skipped as unchanged. -/
theorem deleted_item_is_skipped :
    let w := { edited with
      canvas := edited.canvas.remove 1
      heading := { edited.heading with hash := some (0, 1) } }
    (push batch calm w).outcome = .skipped ∧ w.canvas.items = [] := by
  decide

/-- With the snapshot unread, an edit on Canvas goes unseen (PUSH-17
says the run must warn). -/
theorem unread_snapshot_hides_the_edit :
    let w := { bothEdited with
      heading := { bothEdited.heading with hash := some (0, 1) } }
    (push batch { calm with snapshotFails := true } w).outcome = .skipped ∧
    w.canvas.byId 1 = some ⟨1, 0, 7, 1000⟩ := by
  decide

end PushModel.Counterexamples
