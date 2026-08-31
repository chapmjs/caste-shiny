# TEST-ONLY shim standing in for the visNetwork package, which this sandbox
# cannot reach over the network. Defines just enough of its API surface
# (matching real visNetwork function signatures) so we can exercise the
# real app.R server logic end-to-end with shiny::testServer. Not part of
# the delivered app -- the real app.R calls library(visNetwork) and should,
# on a machine with normal CRAN access, use the real package.
visNetwork <- function(nodes, edges, ...) structure(list(nodes = nodes, edges = edges), class = "visNetwork_stub")
visEdges <- function(graph, ...) graph
visHierarchicalLayout <- function(graph, ...) graph
visNodes <- function(graph, ...) graph
visOptions <- function(graph, ...) graph
visInteraction <- function(graph, ...) graph
visEvents <- function(graph, ...) graph
visNetworkOutput <- function(outputId, ...) shiny::tags$div(id = outputId)
renderVisNetwork <- function(expr, env = parent.frame(), quoted = FALSE) {
  func <- shiny::exprToFunction(expr, env, quoted)
  function() func()
}
