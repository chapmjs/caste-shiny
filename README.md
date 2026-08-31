# CASTE (prototype) -- Phase 1

A Shiny reconstruction of the CET-heuristic conversation loop from Chapter 4
of Gordon Pask's *Conversation, Cognition and Learning*: explore an
entailment mesh, aim at a topic, work through its prerequisites, submit a
structured "model" (the modern stand-in for STATLAB's plugboard), and watch
the system detect understanding and advance the occasion counter -- exactly
the mechanics of Table 4.1 and section 3.

## What's real, what's reconstructed

- **Node names, coordinates, and explanation questions are from the book**
  (Table 4.2 and sections 5.1.2-5.1.3), for an 11-node sub-mesh covering
  STATLAB's "abstract logical models" quadrant: event sets, composite /
  exclusive / inclusive events, and complements.
- **The entailment wiring (`data/edges.csv`) is my own reconstruction**, not
  a traced copy of Plate 3's diagram -- that scan isn't legible enough to
  extract exact arcs. If you have access to a better copy of the thesis
  figure, the wiring is trivial to correct (it's just a CSV).
- **The CET transaction rules (Explore/Aim/Goal/Subgoal, legality checks,
  understanding-detection, occasion counting) are a faithful port** of
  Table 4.1 and section 3.1-3.2's logic -- see `R/conversation_state.R`,
  which is unit-tested against the book's own rules in `tests/test_engine.R`.
- **Grading (`R/grading.R`) is structured/parametric**, as you chose: each
  node's explanation is a constrained selection (checkboxes) CASTE checks by
  rule, the modern equivalent of a plugging-up operation being compared
  against `D0(Ri)`.

## Not yet built (see the phased plan)

- BOSS confidence sampling (H / theta uncertainty and correct-belief scores).
- The tutorial/uncertainty-regulation heuristic (holist/serialist
  classification, next-aim recommendation) -- section 8.
- The rest of the 56-node probability-theory mesh.
- Multi-user auth and persistent (database-backed) logging for Shiny
  Server -- this prototype holds one student's state in memory per browser
  session, which resets when the session ends.
- The Plate-6/7-style "learning strategy" strip view (an occasion-by-
  occasion snapshot of the mesh) -- the transaction log table is the raw
  data for it; the strip renderer itself isn't built yet.
- Teachback proper: right now "understood" requires only a correct and
  complete model (condition 1 of section 3.2), not also a retrospective
  explanation of *how* it was learned (condition 2).

## Running it

```r
# once:
Rscript install.R

# then, from this directory:
shiny::runApp()
```

Or open `app.R` in RStudio and click Run App.

## Deploying to Shiny Server

Copy this whole directory to your Shiny Server apps directory (e.g.
`/srv/shiny-server/caste/`), and make sure the packages in `install.R` are
installed in the R library Shiny Server uses (as the shiny user, or in a
shared site library). No further configuration is needed for this
single-user prototype; multi-user logging (phase 4) will need a database
connection configured separately.

## Testing

```
Rscript tests/test_engine.R        # the CET engine, no Shiny required
Rscript tests/test_app_server.R    # the real Shiny server logic, via shiny::testServer
```

`tests/shim_visNetwork.R` is test-only scaffolding (this sandbox couldn't
reach CRAN to install the real `visNetwork` package); it isn't used by the
app itself and doesn't need to ship with a real deployment.

## Project layout

```
app.R                     UI + server
R/domain.R                loads nodes.csv/edges.csv, entailment-mesh helpers
R/conversation_state.R    the CET heuristic (R6 class): marker state, legality, occasions
R/grading.R                D0(Ri)-equivalent grading rules per node
R/mesh_plot.R              entailment mesh -> visNetwork graph
R/explain_ui.R             structured "STATLAB" input forms per node
data/nodes.csv             the 11-node sub-mesh (from Table 4.2)
data/edges.csv             entailment kernels (conjunctive + one disjunctive node)
tests/                     test_engine.R, test_app_server.R, and the test-only visNetwork shim
```

## Suggested next step

Phase 2: fill out the rest of the 56 nodes from Table 4.2 with real
entailment wiring (needs your judgment call on how faithfully to guess
Plate 3's structure vs. redesigning it) and grading rules per node type.
