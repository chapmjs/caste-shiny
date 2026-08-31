# app.R -- CASTE (Course Assembly System and Tutorial Environment), Phase 1
#
# A modern, single-domain, single-user reconstruction of the CET-heuristic
# conversation loop described in Chapter 4 of Pask's "Conversation,
# Cognition and Learning": explore/aim/goal/subgoal the entailment mesh,
# submit a structured explanation (STATLAB-equivalent), get graded, watch
# nodes go green ("understood"), watch the occasion counter advance.
#
# Domain: a hand-built 11-node sub-mesh of the book's elementary-
# probability-theory example (Table 4.2 / Plate 3), covering STATLAB's
# "abstract logical models" quadrant (event sets, composite / exclusive /
# inclusive events, complements) -- the one part of that quadrant Chapter 4
# specifies precisely enough (section 5.1.2-5.1.3) to grade by rule.
#
# NOT yet in this prototype (see the build plan): BOSS confidence
# sampling, the holist/serialist tutorial heuristic, multi-user auth +
# persistent logging, and the rest of the 56-node mesh. Phase 1 is about
# proving the CET transaction loop end to end.

library(shiny)
library(bslib)
library(visNetwork)
library(DT)

source("R/domain.R")
source("R/grading.R")
source("R/conversation_state.R")
source("R/mesh_plot.R")
source("R/explain_ui.R")

domain <- load_domain("data")

ui <- page_sidebar(
  title = "CASTE -- Course Assembly System and Tutorial Environment (prototype)",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    width = 320,
    h5("Conversation status"),
    verbatimTextOutput("status_box"),
    hr(),
    h5("Legend"),
    tags$div(
      style = "font-size: 0.85em; line-height: 1.9;",
      tags$div(tags$span(style="display:inline-block;width:12px;height:12px;background:#eceff1;margin-right:6px;"), "Not yet reachable"),
      tags$div(tags$span(style="display:inline-block;width:12px;height:12px;background:#b0bec5;margin-right:6px;"), "Ready (legal to goal)"),
      tags$div(tags$span(style="display:inline-block;width:12px;height:12px;background:#64b5f6;margin-right:6px;"), "Explored"),
      tags$div(tags$span(style="display:inline-block;width:12px;height:12px;background:#fdd835;margin-right:6px;"), "Aim"),
      tags$div(tags$span(style="display:inline-block;width:12px;height:12px;background:#f9a825;margin-right:6px;"), "Goal"),
      tags$div(tags$span(style="display:inline-block;width:12px;height:12px;background:#c62828;margin-right:6px;"), "Subgoal (working on)"),
      tags$div(tags$span(style="display:inline-block;width:12px;height:12px;background:#2e7d32;margin-right:6px;"), "Understood")
    ),
    hr(),
    h5("Selected node"),
    uiOutput("selected_node_info"),
    uiOutput("transaction_buttons")
  ),
  layout_columns(
    col_widths = c(12),
    card(
      card_header("Entailment mesh -- ES(R)"),
      visNetworkOutput("mesh", height = "480px")
    ),
    card(
      card_header("Explain -- STATLAB equivalent"),
      uiOutput("explain_panel")
    ),
    card(
      card_header("Transaction log (occasion record)"),
      DTOutput("log_table")
    )
  )
)

server <- function(input, output, session) {
  
  cs <- ConversationState$new(domain)
  rv <- reactiveVal(0)  # bump to force redraw
  selected <- reactiveVal(NULL)
  
  bump <- function() rv(isolate(rv()) + 1)
  
  output$status_box <- renderText({
    rv()
    sprintf(
      "Occasion: %d\nAim: %s\nGoal set: %s\nWorking on: %s\nHead of this sub-mesh understood: %s",
      cs$occasion,
      if (is.null(cs$aim)) "(none)" else cs$aim,
      if (length(cs$goal)) paste(cs$goal, collapse = ", ") else "(none)",
      if (is.null(cs$subgoal)) "(none)" else cs$subgoal,
      if (cs$is_head_understood()) "YES" else "no"
    )
  })
  
  output$mesh <- renderVisNetwork({
    rv()
    render_mesh(domain, cs)
  })
  
  # visNetwork sends an empty/undefined value on deselect (clicking empty
  # canvas, an edge, or Esc) -- as.integer(NULL) is integer(0), NOT NULL,
  # so it must be normalized here or every is.null(nid) guard downstream
  # silently fails on a length-0 vector ("argument is of length zero" /
  # "attempt to select less than one element in get1index").
  observeEvent(input$mesh_node_click, {
    val <- input$mesh_node_click
    selected(if (is.null(val) || length(val) == 0 || is.na(val)) NULL else as.integer(val))
  }, ignoreNULL = FALSE)
  
  has_selection <- function(nid) !is.null(nid) && length(nid) == 1 && !is.na(nid)
  
  output$selected_node_info <- renderUI({
    nid <- selected()
    if (!has_selection(nid)) return(p(em("Click a node in the mesh.")))
    node <- domain_node(domain, nid)
    if (nrow(node) == 0) return(p(em("Click a node in the mesh.")))
    tagList(
      strong(sprintf("R%d = <%s,%s> %s", nid, node$descriptor_1st, node$descriptor_2nd, node$name)),
      p(if (node$primitive) "Primitive -- given from the outset." else node$explain_question)
    )
  })
  
  output$transaction_buttons <- renderUI({
    nid <- selected()
    if (!has_selection(nid)) return(NULL)
    rv()
    tagList(
      actionButton("btn_explore", "Explore", class = "btn-outline-primary btn-sm w-100 mb-1"),
      if (cs$can_aim_for(nid)) actionButton("btn_aim", "Aim for", class = "btn-warning btn-sm w-100 mb-1"),
      if (cs$can_goal(nid)) actionButton("btn_goal", "Goal", class = "btn-outline-warning btn-sm w-100 mb-1"),
      if (cs$can_subgoal(nid)) actionButton("btn_subgoal", "Subgoal (work on)", class = "btn-danger btn-sm w-100 mb-1")
    )
  })
  
  observeEvent(input$btn_explore, { req(selected()); cs$explore(selected()); bump() })
  observeEvent(input$btn_aim,     { req(selected()); cs$aim_for(selected()); bump() })
  observeEvent(input$btn_goal,    { req(selected()); cs$goal_for(selected()); bump() })
  observeEvent(input$btn_subgoal, { req(selected()); cs$subgoal_on(selected()); bump() })
  
  output$explain_panel <- renderUI({
    rv()
    if (is.null(cs$subgoal)) return(p(em("No node currently in work -- select a ready node and choose Subgoal.")))
    node <- domain_node(domain, cs$subgoal)
    tagList(
      h5(sprintf("R%d = <%s,%s> %s", cs$subgoal, node$descriptor_1st, node$descriptor_2nd, node$name)),
      explain_input_ui(node, cs$context),
      actionButton("btn_submit", "Submit model", class = "btn-primary"),
      uiOutput("explain_feedback")
    )
  })
  
  observeEvent(input$btn_submit, {
    node <- domain_node(domain, cs$subgoal)
    answer <- collect_answer(node, input)
    grade <- cs$submit_explanation(cs$subgoal, answer)
    output$explain_feedback <- renderUI({
      cls <- switch(grade$status, correct = "alert-success", incomplete = "alert-warning", "alert-danger")
      div(class = paste("alert mt-2", cls), grade$message)
    })
    bump()
  })
  
  output$log_table <- renderDT({
    rv()
    datatable(cs$log, options = list(pageLength = 8, order = list(list(0, "desc"))), rownames = FALSE)
  })
}

shinyApp(ui, server)
