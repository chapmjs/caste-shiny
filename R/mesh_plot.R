# mesh_plot.R
#
# Renders the entailment mesh as an interactive visNetwork graph -- the
# modern equivalent of CASTE's lamp-lit wall display (Plate 1/3). Node
# color encodes the marker-predicate state (Table 4.1); node shape marks
# primitives vs. working nodes.

library(visNetwork)

node_state <- function(cs, node_id) {
  if (cs$is_understood(node_id)) return("understood")
  if (identical(cs$subgoal, node_id)) return("subgoal")
  if (node_id %in% cs$workset) return("workset")
  if (node_id %in% cs$goal) return("goal")
  if (identical(cs$aim, node_id)) return("aim")
  if (node_id %in% cs$explored) return("explored")
  if (cs$is_ready(node_id)) return("ready")
  "dormant"
}

STATE_COLOR <- c(
  understood = "#2e7d32",  # green lamp
  subgoal    = "#c62828",  # red lamp (working on)
  workset    = "#ef9a9a",  # pale red
  goal       = "#f9a825",  # dim modulated red / amber
  aim        = "#fdd835",  # white/aim lamp -> yellow for visibility
  explored   = "#64b5f6",  # intermittent white -> blue
  ready      = "#b0bec5",  # light grey: legal to aim/goal
  dormant    = "#eceff1"   # not yet reachable
)

STATE_LABEL <- c(
  understood = "Understood", subgoal = "Subgoal (working on)", workset = "In workset",
  goal = "Goal", aim = "Aim", explored = "Explored", ready = "Ready", dormant = "Not yet reachable"
)

#' Build the visNetwork nodes/edges data frames from domain + current state.
mesh_graph_data <- function(domain, cs) {
  nodes <- domain$nodes
  states <- vapply(nodes$node_id, function(id) node_state(cs, id), character(1))

  vis_nodes <- data.frame(
    id = nodes$node_id,
    label = sprintf("<%s,%s>\n%s", nodes$descriptor_1st, nodes$descriptor_2nd, nodes$name),
    shape = ifelse(nodes$primitive, "box", "ellipse"),
    color = unname(STATE_COLOR[states]),
    title = sprintf(
      "<b>R%d = &lt;%s,%s&gt; %s</b><br>%s<br><i>state: %s</i>",
      nodes$node_id, nodes$descriptor_1st, nodes$descriptor_2nd, nodes$name,
      ifelse(nzchar(nodes$explain_question), nodes$explain_question, "(primitive -- given)"),
      STATE_LABEL[states]
    ),
    font.multi = TRUE,
    stringsAsFactors = FALSE
  )

  ed <- domain$edges
  # A node is disjunctive (has alternative routes) if it has more than one
  # distinct kernel; dash all of that node's incoming edges as a visual hint
  # that they're alternatives, not a joint (AND) requirement.
  kernel_counts <- tapply(ed$kernel, ed$node_id, function(k) length(unique(k)))
  vis_edges <- data.frame(
    from = ed$prereq_id, to = ed$node_id,
    arrows = "to",
    dashes = unname(kernel_counts[as.character(ed$node_id)] > 1),
    color = "#90a4ae",
    stringsAsFactors = FALSE
  )

  list(nodes = vis_nodes, edges = vis_edges)
}

render_mesh <- function(domain, cs) {
  gd <- mesh_graph_data(domain, cs)
  visNetwork(gd$nodes, gd$edges, height = "480px", width = "100%") |>
    visEdges(smooth = list(type = "cubicBezier", roundness = 0.4)) |>
    visHierarchicalLayout(direction = "DU", sortMethod = "directed", levelSeparation = 110) |>
    visNodes(font = list(multi = TRUE, size = 14)) |>
    visOptions(nodesIdSelection = FALSE) |>
    visInteraction(hover = TRUE) |>
    visEvents(selectNode = "function(nodes) { Shiny.setInputValue('mesh_node_click', nodes.nodes[0], {priority: 'event'}); }")
}
