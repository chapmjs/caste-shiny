# conversation_state.R
#
# ConversationState is the CET heuristic (B) for one student (A): it holds
# the marker-predicate state of every node (Table 4.1: explored, aim, goal,
# subgoal/workset, understood), enforces each transaction's restriction/
# permission rules, and logs occasions exactly as section 3 describes --
# an occasion ends, and n -> n+1, only when a node becomes understood.
#
# Simplifications from the book, made explicit:
#   - Only one workset node is "live" (subgoal) at a time in this
#     prototype; the book allows concurrent subgoals (Table 4.1, "Work on").
#   - "Understood" requires only a correct-and-complete model (condition 1
#     of section 3.2); we don't yet ask for a separate teachback / "how did
#     you learn this" explanation (condition 2) -- that's flagged as a
#     follow-up, not dropped silently.

library(R6)

ConversationState <- R6Class("ConversationState",
  public = list(
    domain = NULL,
    kernels = NULL,

    understood = NULL,   # named logical, by node_id (character)
    aim = NULL,           # single node_id (integer) or NULL
    goal = NULL,           # integer vector: candidates for workset
    workset = NULL,         # integer vector: legal subgoal candidates
    subgoal = NULL,           # single node_id currently being explained
    explored = NULL,           # integer vector

    occasion = 0L,
    log = NULL,             # data.frame: occasion, time, node_id, transaction, detail
    context = NULL,           # student's own constructions (universe chosen, last composite, ...)

    initialize = function(domain) {
      self$domain <- domain
      self$kernels <- domain_kernels(domain)
      ids <- as.character(domain$nodes$node_id)
      self$understood <- stats::setNames(domain$nodes$primitive, ids)
      self$aim <- NULL
      self$goal <- integer(0)
      self$workset <- integer(0)
      self$subgoal <- NULL
      self$explored <- integer(0)
      self$occasion <- 0L
      self$log <- data.frame(occasion = integer(0), time = character(0),
                              node_id = integer(0), transaction = character(0),
                              detail = character(0), stringsAsFactors = FALSE)
      self$context <- list(satisfied_kernel_routes = character(0))
      invisible(self)
    },

    is_understood = function(node_id) isTRUE(self$understood[[as.character(node_id)]]),

    # A node is "ready" (ent set / at least one kernel satisfied) once one
    # full kernel of prerequisites is understood -- section 2.6(d).
    is_ready = function(node_id) {
      ks <- self$kernels[[as.character(node_id)]]
      if (is.null(ks)) return(TRUE)  # primitive: no prerequisites
      any(vapply(ks, function(k) all(vapply(k, self$is_understood, logical(1))), logical(1)))
    },

    which_kernel_satisfied = function(node_id) {
      ks <- self$kernels[[as.character(node_id)]]
      if (is.null(ks)) return(integer(0))
      sat <- vapply(ks, function(k) all(vapply(k, self$is_understood, logical(1))), logical(1))
      as.integer(names(ks))[sat]
    },

    log_txn = function(node_id, transaction, detail = "") {
      self$log <- rbind(self$log, data.frame(
        occasion = self$occasion, time = format(Sys.time(), "%H:%M:%S"),
        node_id = node_id, transaction = transaction, detail = detail,
        stringsAsFactors = FALSE))
    },

    # -- Table 4.1 transactions ------------------------------------------

    explore = function(node_id) {
      self$explored <- union(self$explored, node_id)
      self$log_txn(node_id, "Explore")
      invisible(TRUE)
    },

    can_aim_for = function(node_id) !self$is_understood(node_id),

    aim_for = function(node_id) {
      if (!self$can_aim_for(node_id)) {
        return(list(ok = FALSE, message = "Already understood -- not a legal aim."))
      }
      self$aim <- node_id
      self$goal <- integer(0)
      self$workset <- integer(0)
      self$subgoal <- NULL
      self$log_txn(node_id, "AimFor")
      list(ok = TRUE, message = sprintf("Aim set to node %d.", node_id))
    },

    # legal goal: not understood, and entailed by (a prerequisite of) aim
    can_goal = function(node_id) {
      if (is.null(self$aim)) return(FALSE)
      if (self$is_understood(node_id)) return(FALSE)
      node_id %in% domain_ancestors(self$domain, self$aim) || node_id == self$aim
    },

    goal_for = function(node_id) {
      if (!self$can_goal(node_id)) {
        return(list(ok = FALSE, message = "Not legal: must be a prerequisite of your current aim, and not already understood."))
      }
      self$goal <- union(self$goal, node_id)
      self$log_txn(node_id, "Goal")
      list(ok = TRUE, message = sprintf("Node %d added to goal list.", node_id))
    },

    # legal subgoal: node is a goal candidate AND ready (its own
    # prerequisites are understood) -- section 2.6(d)'s legality check.
    can_subgoal = function(node_id) {
      node_id %in% self$goal && self$is_ready(node_id)
    },

    subgoal_on = function(node_id) {
      if (!self$can_subgoal(node_id)) {
        return(list(ok = FALSE, message = "Not legal yet: this node's own prerequisites aren't all understood."))
      }
      self$workset <- union(self$workset, node_id)
      self$subgoal <- node_id
      self$log_txn(node_id, "Subgoal")
      list(ok = TRUE, message = sprintf("Now working on node %d -- submit an explanation.", node_id))
    },

    # Submit a structured "model" (STATLAB-equivalent) in reply to the
    # explanation-eliciting question for the current subgoal.
    submit_explanation = function(node_id, answer) {
      if (!identical(self$subgoal, node_id)) {
        return(list(status = "mistaken", message = "This node isn't your current subgoal."))
      }
      grade <- grade_answer(node_id, answer, self$context)
      self$log_txn(node_id, "Explain", grade$status)

      if (grade$status == "correct") {
        self$understood[[as.character(node_id)]] <- TRUE
        self$workset <- setdiff(self$workset, node_id)
        self$goal <- setdiff(self$goal, node_id)
        self$subgoal <- NULL
        self$occasion <- self$occasion + 1L
        self$log_txn(node_id, "Understood", sprintf("occasion %d", self$occasion))
        private$update_context(node_id, answer)
        if (identical(self$aim, node_id)) self$aim <- NULL
      }
      grade
    },

    is_head_understood = function() {
      heads <- domain_head_candidates(self$domain)
      length(heads) > 0 && all(vapply(heads, self$is_understood, logical(1)))
    }
  ),

  private = list(
    update_context = function(node_id, answer) {
      if (node_id == 22) self$context$universe <- answer$universe
      if (node_id == 23) self$context$last_composite <- answer$composite
      if (node_id == 24) self$context$satisfied_kernel_routes <- union(self$context$satisfied_kernel_routes, "exclusive")
      if (node_id == 25) self$context$satisfied_kernel_routes <- union(self$context$satisfied_kernel_routes, "inclusive")
    }
  )
)
