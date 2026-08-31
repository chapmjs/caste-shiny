# Exercises the REAL app.R server logic (unmodified) via shiny::testServer,
# with visNetwork's functions shimmed (network-restricted sandbox only --
# see shim_visNetwork.R). Run: Rscript tests/test_app_server.R

setwd(if (file.exists("app.R")) "." else "..")

source("tests/shim_visNetwork.R")  # defines visNetwork()/visEdges()/... in globalenv

library <- function(package, ...) {
  pkg <- as.character(substitute(package))
  if (pkg == "visNetwork") return(invisible(NULL))  # already shimmed above
  base::library(pkg, character.only = TRUE, ...)
}

ok <- function(cond, msg) if (!isTRUE(cond)) stop("FAILED: ", msg) else cat("ok  -", msg, "\n")

source("app.R", local = FALSE)  # defines ui, server, domain in globalenv (shinyApp() at the
                                 # end just builds an app object, doesn't launch/block)

shiny::testServer(server, {
  # 1. Nothing selected yet.
  ok(is.null(selected()), "no node selected initially")

  # 2. Select node 22 (Event set) -- ready immediately (prereqs are primitives).
  session$setInputs(mesh_node_click = 22)
  ok(identical(selected(), 22L), "clicking the mesh sets selected()")
  ok(cs$can_aim_for(22), "node 22 is a legal aim target")

  # 3. Aim -> Goal -> Subgoal via the actual button observers.
  session$setInputs(btn_aim = 1)
  ok(identical(cs$aim, 22L), "btn_aim sets cs$aim to 22")

  session$setInputs(btn_goal = 1)
  ok(22L %in% cs$goal, "btn_goal adds 22 to cs$goal")

  session$setInputs(btn_subgoal = 1)
  ok(identical(cs$subgoal, 22L), "btn_subgoal sets cs$subgoal to 22")

  # 4. Submit an explanation through the real explain-panel wiring.
  session$setInputs(ans_universe = c("a", "b", "c"))
  session$setInputs(btn_submit = 1)
  ok(cs$is_understood(22), "submitting a valid universe marks node 22 understood")
  ok(cs$occasion == 1L, "occasion advanced to 1 through the Shiny server, not just the bare engine")

  # 5. Status text reflects the new state.
  status <- output$status_box
  ok(grepl("Occasion: 1", status), "status_box text shows the new occasion count")

  # 6. Move on to node 23, now ready.
  session$setInputs(mesh_node_click = 23)
  ok(cs$is_ready(23), "node 23 became ready after 22 was understood")
  session$setInputs(btn_aim = 1)
  session$setInputs(btn_goal = 1)
  session$setInputs(btn_subgoal = 1)
  session$setInputs(ans_composite = c("a", "b"))
  session$setInputs(btn_submit = 1)
  ok(cs$is_understood(23), "node 23 understood through the app")
  ok(cs$occasion == 2L, "occasion advanced to 2")

  # 7. Illegal transaction guard: cannot subgoal a node that isn't ready.
  session$setInputs(mesh_node_click = 28)
  ok(!cs$can_subgoal(28), "node 28 not yet subgoal-able (complementation prereq not understood)")
})

cat("\nALL SHINY SERVER TESTS PASSED\n")
