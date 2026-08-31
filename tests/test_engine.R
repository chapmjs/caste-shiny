# Standalone smoke test of the CET engine (no Shiny required).
# Run: Rscript tests/test_engine.R

root <- if (file.exists("R/domain.R")) "." else if (file.exists("../R/domain.R")) ".." else
  stop("Run this script from the project root or from tests/")
source(file.path(root, "R", "domain.R"))
source(file.path(root, "R", "grading.R"))
source(file.path(root, "R", "conversation_state.R"))

stopifnot_msg <- function(cond, msg) if (!isTRUE(cond)) stop("FAILED: ", msg) else cat("ok  -", msg, "\n")

domain <- load_domain(file.path(root, "data"))
stopifnot_msg(nrow(domain$nodes) == 11, "loaded 11 nodes")
stopifnot_msg(nrow(domain$edges) == 12, "loaded 12 edges")

cs <- ConversationState$new(domain)

# Primitives should start understood; working nodes should not.
stopifnot_msg(cs$is_understood(40), "primitive node 40 (Universe) starts understood")
stopifnot_msg(!cs$is_understood(22), "node 22 (Event set) starts NOT understood")

# 22's prerequisites (40, 41) are both primitives -> should be ready immediately.
stopifnot_msg(cs$is_ready(22), "node 22 is ready (its prereqs are understood)")
stopifnot_msg(!cs$is_ready(23), "node 23 is NOT ready yet (needs 22 first)")

# Illegal aim: can't aim for an already-understood node.
stopifnot_msg(!cs$can_aim_for(40), "cannot aim for an already-understood primitive")

# Legal flow: aim -> goal -> subgoal -> explain -> understood, node 22.
r <- cs$aim_for(26)
stopifnot_msg(r$ok, "aim for head-ish node 26 (Structural model)")

r <- cs$goal_for(22)
stopifnot_msg(r$ok, "goal node 22 (prerequisite of 26 via the chain)")

r <- cs$subgoal_on(22)
stopifnot_msg(r$ok, "subgoal on node 22 (ready: prereqs understood)")

# Illegal explanation: empty universe.
grade <- cs$submit_explanation(22, list(universe = character(0)))
stopifnot_msg(grade$status == "mistaken", "empty event-set submission correctly rejected")
stopifnot_msg(!cs$is_understood(22), "node 22 still not understood after mistaken submission")

# Correct explanation.
grade <- cs$submit_explanation(22, list(universe = c("a","b","c")))
stopifnot_msg(grade$status == "correct", "valid event-set submission accepted")
stopifnot_msg(cs$is_understood(22), "node 22 now understood")
stopifnot_msg(cs$occasion == 1L, "occasion counter advanced to 1")
stopifnot_msg(identical(cs$context$universe, c("a","b","c")), "context remembers chosen universe")

# Now 23 should become ready (22 + primitive 44 both understood).
stopifnot_msg(cs$is_ready(23), "node 23 now ready after 22 understood")

r <- cs$goal_for(23); stopifnot_msg(r$ok, "goal node 23")
r <- cs$subgoal_on(23); stopifnot_msg(r$ok, "subgoal on node 23")
grade <- cs$submit_explanation(23, list(composite = c("a","b")))
stopifnot_msg(grade$status == "correct", "composite event {a,b} accepted")
stopifnot_msg(cs$occasion == 2L, "occasion counter advanced to 2")

# 24 (exclusive) and 25 (inclusive) both become ready once 23 + primitive 38 understood.
stopifnot_msg(cs$is_ready(24), "node 24 (exclusive) now ready")
stopifnot_msg(cs$is_ready(25), "node 25 (inclusive) now ready")

cs$goal_for(24); cs$subgoal_on(24)
bad <- cs$submit_explanation(24, list(set_a = c("a","b"), set_b = c("b","c")))
stopifnot_msg(bad$status == "mistaken", "overlapping sets correctly rejected as 'exclusive'")
good <- cs$submit_explanation(24, list(set_a = c("a","b"), set_b = c("c")))
stopifnot_msg(good$status == "correct", "disjoint sets accepted as exclusive events")
stopifnot_msg(cs$occasion == 3L, "occasion counter advanced to 3")

# 26 (Structural model) is disjunctive: ready via EITHER 24 or 25.
stopifnot_msg(cs$is_ready(26), "node 26 ready via the exclusive-events route alone (disjunctive kernel)")
stopifnot_msg(identical(cs$which_kernel_satisfied(26), 1L), "kernel 1 (via node 24) is the satisfied one")

cs$goal_for(26)
r <- cs$subgoal_on(26)
stopifnot_msg(r$ok, "subgoal on 26 now legal")
grade <- cs$submit_explanation(26, list(route = "exclusive"))
stopifnot_msg(grade$status == "correct", "reflect answer accepted for node 26")
stopifnot_msg(cs$occasion == 4L, "occasion counter advanced to 4")

# Illegal-transaction guards
r <- cs$goal_for(28)
stopifnot_msg(!r$ok, "cannot goal node 28 with no aim currently set (aim cleared when 26 understood... wait check)")

cat("\nFull transaction log:\n")
print(cs$log)

cat("\nALL TESTS PASSED\n")
