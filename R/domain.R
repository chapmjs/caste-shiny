# domain.R
#
# Loads the conversational domain R = <D1(R), D0(R)>, i.e. the entailment
# mesh (nodes.csv/edges.csv) plus a set of grading functions that stand in
# for STATLAB's task structure TS(R) / D0(Ri) for this prototype branch.
#
# This is a deliberately small, hand-authored sub-mesh (the "abstract
# logical models" quadrant of STATLAB: event sets, composite / exclusive /
# inclusive events, complements) built from node names, descriptor
# coordinates, and explanation-eliciting questions that Chapter 4 gives
# verbatim (Table 4.2, section 5.1.2-5.1.3). The entailment wiring (edges.csv)
# is a reasonable reconstruction consistent with the text, NOT a traced copy
# of Plate 3's diagram, which isn't legible at the resolution available.

#' Load the domain: node table + entailment edges, grouped into kernels.
load_domain <- function(data_dir = "data") {
  nodes <- utils::read.csv(file.path(data_dir, "nodes.csv"), stringsAsFactors = FALSE, colClasses = "character")
  edges <- utils::read.csv(file.path(data_dir, "edges.csv"), stringsAsFactors = FALSE, colClasses = "character")

  nodes$node_id <- as.integer(nodes$node_id)
  nodes$primitive <- as.logical(nodes$primitive)
  edges$node_id <- as.integer(edges$node_id)
  edges$kernel <- as.integer(edges$kernel)
  edges$prereq_id <- as.integer(edges$prereq_id)

  list(nodes = nodes, edges = edges)
}

#' Kernels (Ent Set k,i in Pask's notation): a named list, one entry per
#' node that has prerequisites, each entry a list of integer vectors (one
#' per kernel/alternative route).
domain_kernels <- function(domain) {
  ed <- domain$edges
  out <- list()
  for (nid in unique(ed$node_id)) {
    sub <- ed[ed$node_id == nid, ]
    out[[as.character(nid)]] <- split(sub$prereq_id, sub$kernel)
  }
  out
}

#' All prerequisites of a node, transitively (its Ent Set), used to check
#' whether a node is legally "entailed by" a given aim.
domain_ancestors <- function(domain, node_id) {
  kernels <- domain_kernels(domain)
  seen <- integer(0)
  frontier <- node_id
  while (length(frontier)) {
    nid <- frontier[1]; frontier <- frontier[-1]
    ks <- kernels[[as.character(nid)]]
    if (!is.null(ks)) {
      for (k in ks) {
        new <- setdiff(k, seen)
        seen <- c(seen, new)
        frontier <- c(frontier, new)
      }
    }
  }
  unique(seen)
}

#' Node metadata lookup.
domain_node <- function(domain, node_id) {
  domain$nodes[domain$nodes$node_id == node_id, ]
}

domain_head_candidates <- function(domain) {
  # nodes that are nobody's prerequisite = provisional "head" of this sub-mesh
  all_ids <- domain$nodes$node_id
  as_prereq <- unique(domain$edges$prereq_id)
  setdiff(all_ids, as_prereq)
}
