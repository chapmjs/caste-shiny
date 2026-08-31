# grading.R
#
# Stand-in for STATLAB / D0(Ri): given a node and a structured "model" the
# student submitted (the modern equivalent of a plugging-up operation),
# decide whether it is correct-and-complete, correct-but-incomplete, or
# mistaken -- mirroring the three-way evaluation described in section 5.5.
#
# Each grading function returns a list:
#   status  = "correct" | "incomplete" | "mistaken"
#   message = feedback shown to the student (what CASTE's B heuristic would
#             say about how the model is at fault, section 5.1.3)

#' Universe of abstract events used by this prototype branch.
UNIVERSE <- letters[1:8]

#' Dispatch grading by node_id. `answer` is a list whose shape depends on
#' the node's explain_type (see nodes.csv).
grade_answer <- function(node_id, answer, context) {
  switch(as.character(node_id),
    "22" = grade_select_universe(answer),
    "23" = grade_select_composite(answer, context),
    "24" = grade_classify_pair(answer, context, want = "exclusive"),
    "25" = grade_classify_pair(answer, context, want = "inclusive"),
    "28" = grade_select_complement(answer, context),
    "26" = grade_reflect(answer, context),
    stop("No grading rule for node ", node_id)
  )
}

grade_select_universe <- function(answer) {
  sel <- answer$universe
  if (is.null(sel) || length(sel) == 0) {
    return(list(status = "mistaken", message = "An event set needs at least one event -- select at least one."))
  }
  if (length(sel) > 8) {
    return(list(status = "mistaken", message = "R22 restricts the event set to at most 8 events."))
  }
  list(status = "correct", message = sprintf("Event set {%s} accepted as your universe of events.", paste(sel, collapse = ", ")))
}

grade_select_composite <- function(answer, context) {
  sel <- answer$composite
  universe <- context$universe
  if (is.null(sel) || length(sel) < 2) {
    return(list(status = "mistaken", message = "A composite event is a class of two or more elementary events -- select at least two."))
  }
  if (!all(sel %in% universe)) {
    return(list(status = "mistaken", message = "Every element of a composite event must belong to the event set you defined for R22."))
  }
  list(status = "correct", message = sprintf("Composite event {%s} accepted.", paste(sel, collapse = ", ")))
}

grade_classify_pair <- function(answer, context, want = c("exclusive", "inclusive")) {
  want <- match.arg(want)
  a <- answer$set_a
  b <- answer$set_b
  universe <- context$universe
  if (is.null(a) || is.null(b) || length(a) == 0 || length(b) == 0) {
    return(list(status = "mistaken", message = "Choose two non-empty subsets of the event set."))
  }
  if (!all(c(a, b) %in% universe)) {
    return(list(status = "mistaken", message = "Both subsets must be drawn from the event set you defined for R22."))
  }
  overlap <- intersect(a, b)
  is_exclusive <- length(overlap) == 0
  if (want == "exclusive" && !is_exclusive) {
    return(list(status = "mistaken", message = sprintf("These sets share {%s} -- exclusive events must have no elements in common.", paste(overlap, collapse = ", "))))
  }
  if (want == "inclusive" && is_exclusive) {
    return(list(status = "mistaken", message = "These sets share no elements -- inclusive events must overlap in at least one."))
  }
  if (identical(sort(a), sort(b))) {
    return(list(status = "incomplete", message = "Choose two distinct subsets, not the same set twice."))
  }
  list(status = "correct", message = sprintf("{%s} and {%s} correctly modelled as %s events.", paste(a, collapse=", "), paste(b, collapse=", "), want))
}

grade_select_complement <- function(answer, context) {
  composite <- context$last_composite
  universe <- context$universe
  sel <- answer$complement
  if (is.null(composite)) {
    return(list(status = "mistaken", message = "Model a composite event (R23) before attempting its complement."))
  }
  expected <- sort(setdiff(universe, composite))
  if (is.null(sel)) sel <- character(0)
  if (identical(sort(sel), expected)) {
    list(status = "correct", message = sprintf("Complement {%s} of composite event {%s} correctly and completely modelled.", paste(expected, collapse=", "), paste(composite, collapse=", ")))
  } else {
    list(status = "mistaken", message = "The complement must contain every event in the universe not in the composite event -- one and only one correct answer.")
  }
}

grade_reflect <- function(answer, context) {
  route <- answer$route
  satisfied <- context$satisfied_kernel_routes  # character vector, e.g. c("exclusive")
  if (is.null(route) || !(route %in% satisfied)) {
    return(list(status = "mistaken", message = "You haven't actually understood a route to this node yet -- pick the distinction (exclusive or inclusive) you have working-set understanding of."))
  }
  list(status = "correct", message = sprintf("Structural model accepted via the %s-events route.", route))
}
