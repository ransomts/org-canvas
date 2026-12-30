# A Lean model of one heading's push

A small model, in [Lean 4](https://lean-lang.org), of what a file sync does with one heading (`documentation/specs/push-pipeline.org`, PUSH-15 to PUSH-34), with proofs about it. It describes the code as it is, known faults included, not as it should be.

A proof about a model says nothing about Emacs Lisp by itself. The link is a test: `test/org-canvas-push-model-test.el` runs the real `org-canvas-sync-announcements` against a fake Canvas in the scenarios of `test/push-model/scenarios.eld` and compares the requests, the counters, the Org file and Canvas with what the model predicted. That is evidence on those scenarios, not proof that the code and the model agree everywhere.

## Files

- `PushModel/Model.lean`: the model. Each definition names the function it stands for.
- `PushModel/Theorems.lean`: what holds, and under which hypotheses.
- `PushModel/Counterexamples.lean`: a concrete run showing what happens without each hypothesis.
- `Scenarios.lean`: writes the scenarios and predictions.
- `Axioms.lean`: prints what the main theorems rest on.

## What is proved

For every world, configuration and combination of the model's faults, unless a hypothesis says otherwise:

- `dryRun_writes_nothing`: a dry run sends no write and changes neither Canvas, the heading nor the file's header.
- `no_create_when_title_held`: an unstamped heading is never created when the snapshot was read and shows its title, unless the strategy is `create` or the item is deleted in mid-push.
- `no_create_when_stamp_live`: a stamped heading is never created again while its item exists at the PUT.
- `no_create_after_404_with_twin`: after a 404 the title's item is updated, not created again, if the search is answered and the strategy is not `create`.
- `skip_keeps_newer_item`: under `skip`, an item newer than the baseline is left alone, given detection on, a baseline, and an answered check.
- `synced_means_agreement`: after `synced`, the stamp names an item with the heading's title and body, unless a write timed out. A timed-out write must have landed, and no other item may carry the title.
- `skipped_means_agreement`: after any history of Org edits, Canvas edits, creates, deletes and syncs, starting from a new heading and free of the timeouts just named, a heading skipped as unchanged matches its item, if the snapshot was read and the item exists.
- `canvas_edit_survives_skip`: after any such history, an edit made on Canvas between two syncs survives the second under `skip`, given a baseline of the heading's own, detection on, and an answered check.

## What goes wrong without the hypotheses

- `race_loses_the_edit`: an edit made between the check and the PUT is overwritten, and the push reports synced.
- `lost_put_is_recorded_as_synced`, `lost_put_always_lies`: a PUT that times out without landing is reported as synced, because the search finds the item that was there already. Canvas keeps the old text and the next sync skips the heading.
- `timeout_moves_the_stamp`: when two items share a title, a timeout can move the heading's stamp to the other one.
- `unread_snapshot_creates_a_second_copy`, `no_detection_creates_a_second_copy`, `failed_search_creates_a_second_copy`: the three ways a second copy is made.
- `deleted_item_is_skipped`: an item deleted on Canvas still leaves its unchanged heading skipped.
- `failed_check_loses_the_edit`, `no_detection_loses_the_edit`, `no_baseline_loses_the_edit`, `header_minute_loses_the_edit`, `unread_snapshot_hides_the_edit`: the rest, most of them stated in the spec.

## What is assumed

- Canvas's clock never repeats and its ids are fresh. Real timestamps have one-second resolution, so an edit in the same second as a push is outside the proofs.
- Two different contents never have the same payload hash.
- Canvas stores what it is sent.
- A search and the snapshot show every item as it is at that moment, and a search answers the first item with the exact title.

## What it does not cover

Files of several headings, module items, questions and other children, rubrics, uploads, features with their own sync loop, follow-up writes, scheduled dates (PUSH-22), prompts and their capital answers, rate limits, refusals, `CANVAS_DELETED`, body fragments, and pushes at point (which read one item instead of the list).

The scenario file holds a part of the finite set the generator crosses: the first scenario of each kind of behaviour the model shows, the ordinary worlds with one thing gone wrong, and a thin sample of the rest.

## Running it

```bash
formal/regenerate.sh           # check the proofs, write the scenario file
formal/regenerate.sh --check   # fail when the committed file is stale
eldev test org-canvas-push-model-test.el
```

The script needs `lake`; the test does not. CI does not run the script, so run it after changing the model. When a change to the push makes the test fail, decide whether the new behavior is intended, change `Model.lean` to match, and let Lean say which theorems still hold.
