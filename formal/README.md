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
- `no_create_after_404_with_twin`: after a 404 a title that is still on Canvas is not created again, if the snapshot was read or the search is answered and the strategy is not `create`.
- `lost_item_leaves_twin`: under `skip`, a heading whose own item is gone changes nothing on Canvas while another item holds its title.
- `skip_keeps_newer_item`: under `skip`, an item newer than the baseline is left alone, given detection on, a baseline, and an answered check.
- `unread_list_creates_nothing`: with the snapshot unread, nothing is created, unless the strategy is `create`.
- `synced_means_agreement`: after `synced`, the stamp names an item with the heading's title and body. When a write timed out this needs two things (`Trusted`): the snapshot was read or no other item carries the title, and a lost update did not coincide with somebody else's edit of the item.
- `lost_put_is_not_synced`: an update that never landed, with nobody else editing the item, is reported failed and leaves everything as it was.
- `missing_item_is_named`: an unchanged heading whose item is gone is reported as gone, and nothing is sent.
- `skipped_means_agreement`: after any history of Org edits, Canvas edits, creates, deletes and syncs, starting from a new heading and free of the timeouts just named, a heading skipped as unchanged matches its item, if detection is on, the snapshot was read and the item exists.
- `canvas_edit_survives_skip`: after any such history, an edit made on Canvas between two syncs survives the second under `skip`, given a baseline of the heading's own, detection on, and an answered check.

## What goes wrong without the hypotheses

- `race_loses_the_edit`: an edit made between the check and the PUT is overwritten, and the push reports synced.
- `lost_put_with_an_edit_lies`: a PUT is lost in the moment somebody edits the item. Their edit makes the item newer, so the push reports synced and the next sync skips the heading.
- `landed_put_can_fail`: with neither the check nor the snapshot answered, an update that did land is reported failed. The next sync sends it again.
- `lost_create_can_take_an_older_item`: under `create` with the snapshot unread, a lost POST is taken to have made an item that was there before.
- `failed_search_creates_a_second_copy`: after a 404 with the snapshot unread, a search that fails lets a second copy through.
- `unsure_deletion_is_skipped`: when the read that would settle a deletion fails, the heading is an ordinary skip.
- `failed_check_loses_the_edit`, `no_detection_loses_the_edit`, `no_baseline_loses_the_edit`, `header_minute_loses_the_edit`, `unread_snapshot_hides_the_edit`: the rest, most of them stated in the spec.

## What it was good for

The first version described the code of 1.0.0. It found no fault the simulator had not, but it gave the exact condition under which a timed-out update was wrongly recorded as sent, and showed that turning conflict detection off also turned the duplicate guard off. Both were changed on 2026-12-30, with the rule for deleted items and for an unread list; the counterexamples that stated them became theorems, and the scenarios checked the new code against the new model.

## What is assumed

- Canvas gives every item a time of its last change. It does for assignments and pages. It does **not** for announcements, discussions, classic quizzes, modules or groups (measured on 2026-12-30), so the theorems say nothing directly about those. For announcements, discussions and classic quizzes the package compares the content instead (PUSH-59): a change of the content takes the place of a later time. That comparison is outside the model, and its stand-in is the simulator, whose histories run without a time as well (`test/org-canvas-push-simulation-test.el`). Modules and groups have neither, and `no_baseline_loses_the_edit` is what happens to them. The scenarios run the announcement sync because it is the simplest, against a fake that adds the time.
- One request is sent once. The transport below the model keeps to that for a POST (PUSH-55).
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
