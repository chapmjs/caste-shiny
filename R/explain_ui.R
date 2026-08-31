# explain_ui.R
#
# Builds the "STATLAB-equivalent" structured explanation form for a node,
# based on its explain_type, and reads the submitted answer back out of
# Shiny's `input`. This replaces plugging up sockets on a panel with
# checkbox/select inputs -- same idea (a constrained structured
# construction CASTE can check by rule), modern medium.

explain_input_ui <- function(node, context) {
  ns_universe <- context$universe %||% character(0)
  switch(node$explain_type,
    select_universe = tagList(
      p(node$explain_question),
      checkboxGroupInput("ans_universe", "Select the events in your universe (max 8):",
                          choices = LETTERS_UNIVERSE, inline = TRUE)
    ),
    select_composite = tagList(
      p(node$explain_question),
      checkboxGroupInput("ans_composite", "Select two or more elements from your event set:",
                          choices = ns_universe, inline = TRUE)
    ),
    classify_pair = tagList(
      p(node$explain_question),
      fluidRow(
        column(6, checkboxGroupInput("ans_set_a", "Subset A:", choices = ns_universe, inline = TRUE)),
        column(6, checkboxGroupInput("ans_set_b", "Subset B:", choices = ns_universe, inline = TRUE))
      )
    ),
    select_complement = tagList(
      p(node$explain_question),
      p(strong("Composite event to complement: "),
        if (length(context$last_composite)) paste0("{", paste(context$last_composite, collapse = ", "), "}") else "(none yet -- model R23 first)"),
      checkboxGroupInput("ans_complement", "Select the complement (every event NOT in the composite event):",
                          choices = ns_universe, inline = TRUE)
    ),
    reflect = tagList(
      p(node$explain_question),
      radioButtons("ans_route", NULL, choices = c("Exclusive events" = "exclusive", "Inclusive events" = "inclusive"))
    ),
    p("No explanation form defined for this node yet.")
  )
}

#' Collect the submitted answer from `input`, shaped for grade_answer().
collect_answer <- function(node, input) {
  switch(node$explain_type,
    select_universe = list(universe = input$ans_universe),
    select_composite = list(composite = input$ans_composite),
    classify_pair = list(set_a = input$ans_set_a, set_b = input$ans_set_b),
    select_complement = list(complement = input$ans_complement),
    reflect = list(route = input$ans_route),
    list()
  )
}

LETTERS_UNIVERSE <- letters[1:8]

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
