import PushModel
open PushModel
#print axioms dryRun_writes_nothing
#print axioms no_create_when_title_held
#print axioms no_create_when_stamp_live
#print axioms no_create_after_404_with_twin
#print axioms lost_item_leaves_twin
#print axioms skip_keeps_newer_item
#print axioms synced_means_agreement
#print axioms skipped_means_agreement
#print axioms canvas_edit_survives_skip
#print axioms Counterexamples.race_loses_the_edit
#print axioms unread_list_creates_nothing
#print axioms lost_put_is_not_synced
#print axioms missing_item_is_named
#print axioms Counterexamples.lost_put_with_an_edit_lies
#print axioms Counterexamples.lost_create_can_take_an_older_item
