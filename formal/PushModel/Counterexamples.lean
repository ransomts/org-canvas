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
is gone, and no second item is made.  Under `adopt` the title's item is
updated; under `skip` it is left alone. -/
theorem twin_is_updated_after_404 :
    let w := { edited with heading := { edited.heading with stamp := some 4 } }
    let r := push { batch with onDuplicate := .adopt } calm w
    (push batch calm w).outcome = .duplicate ∧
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

/-- A lost PUT is told apart: the item is no newer than it was, so the
push fails, and the next sync, calm, sends it again. -/
theorem lost_put_is_sent_again :
    let r := push batch { calm with fault := .timeoutLost } edited
    let again := push batch calm r.world
    r.outcome = .failed ∧ r.world = edited ∧
    again.outcome = .synced ∧
    again.world.canvas.byId 1 = some ⟨1, 0, 1, 1000⟩ := by
  decide

/-- Unless somebody edits the item in the very moment the PUT is lost:
their edit, body 7, is what makes the item newer.  The next sync skips
the heading as unchanged. -/
theorem lost_put_with_an_edit_lies :
    let r := push batch
      { calm with fault := .timeoutLost, between := .edit 0 7 } edited
    r.outcome = .synced ∧
    r.world.canvas.byId 1 = some ⟨1, 0, 7, 1000⟩ ∧
    r.world.heading.hash = some (0, 1) ∧
    (push batch calm r.world).outcome = .skipped := by
  decide

/-- Two items share the title and the heading owns the second.  A PUT
that landed but timed out is found under its own id, and the stamp
stays. -/
theorem landed_put_keeps_its_stamp :
    let w : World :=
      { canvas := ⟨[⟨1, 0, 3, 50⟩, ⟨5, 0, 0, 100⟩], 10, 1000⟩
        heading := ⟨0, 1, some 5, some 100, some (0, 0)⟩
        header := some 120 }
    let r := push batch { calm with fault := .timeoutLanded } w
    r.outcome = .synced ∧ r.world.heading.stamp = some 5 ∧
    r.world.canvas.byId 5 = some ⟨5, 0, 1, 1000⟩ := by
  decide

/-- With nothing read before the PUT there is nothing to compare, and an
update that did land is reported as failed. -/
theorem landed_put_can_fail :
    let r := push batch { calm with
      fault := .timeoutLanded, snapshotFails := true, checkFails := true } edited
    r.outcome = .failed ∧ r.world.canvas.byId 1 = some ⟨1, 0, 1, 1000⟩ := by
  decide

/-! ## Creates that make a second copy -/

/-- An unstamped heading whose title Canvas already holds. -/
def unstamped : World :=
  { edited with heading := ⟨0, 1, none, none, none⟩ }

/-- With the snapshot read, the duplicate guard stops it. -/
theorem guard_stops : (push batch calm unstamped).outcome = .duplicate := by
  decide

/-- With no readable snapshot nothing can be looked up, and nothing is
created. -/
theorem unread_snapshot_holds_back :
    let r := push batch { calm with snapshotFails := true } unstamped
    r.outcome = .failed ∧ r.world = unstamped ∧ r.requests = [.list] := by
  decide

/-- Turning conflict detection off leaves the duplicate guard on. -/
theorem guard_stops_without_detection :
    (push { batch with detect := false } calm unstamped).outcome = .duplicate := by
  decide

/-- Under `create`, with the list unread, a POST that was lost is taken
to have made the item that was there all along. -/
theorem lost_create_can_take_an_older_item :
    let r := push { batch with onDuplicate := .create }
      { calm with snapshotFails := true, fault := .timeoutLost } unstamped
    r.outcome = .synced ∧ r.world.heading.stamp = some 1 ∧
    r.world.canvas.byId 1 = some ⟨1, 0, 0, 100⟩ := by
  decide

/-- After a 404, with the list unread too, a search that fails counts as
one that found nothing. -/
theorem failed_search_creates_a_second_copy :
    let w := { edited with heading := { edited.heading with stamp := some 4 } }
    let r := push batch { calm with snapshotFails := true, searchFails := true } w
    r.outcome = .synced ∧ (r.world.canvas.titled 0).length = 2 := by
  decide

/-! ## "Unchanged" that is not -/

/-- The snapshot shows the item gone, but the read that would settle it
fails: an ordinary skip. -/
theorem unsure_deletion_is_skipped :
    let w := { edited with
      canvas := edited.canvas.remove 1
      heading := { edited.heading with hash := some (0, 1) } }
    (push batch { calm with checkFails := true } w).outcome = .skipped ∧
    (push batch calm w).outcome = .gone := by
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
