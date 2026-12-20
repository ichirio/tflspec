# Moved out of tests/testthat/test-fig-plot-routed.R (attic).

test_that("a km report with plot.risk_title passes the design check, expanded or not", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), "FRT-1")
  for (nm in c("survival", "cumulative")) {
    o <- fig_routed_report(list(risk_title = "Subjects at risk", x_max = 24),
                           if (nm == "survival") km_survival_args(by = "TRT01A") else km_cumulative_args(by = "TRT01A"))
    # as written (the template named)
    expect_identical(nrow(tfl_check_fig_design(tflspec:::.fig_design_of_output(o))), 0L, info = nm)
    # as tflplanner opens it (no template, the plot settings joined)
    pd <- fig_routed_planner_design(o, d)
    expect_null(pd$template)
    expect_identical(pd$plot$risk_title, "Subjects at risk")
    expect_identical(nrow(tfl_check_fig_design(structure(pd, class = "tfl_fig_design"))), 0L, info = nm)
  }
})

test_that("tfl_check_spec() passes a km report with plot.risk_title, and its title reaches the code", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("ggsurvfit")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), "FRT-2")
  o <- fig_routed_report(list(risk_title = "Subjects at risk"))
  tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
  p <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  expect_identical(nrow(p[p$level == "error", , drop = FALSE]), 0L)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(o$id, ".yml"))), st)
  code <- paste(suppressMessages(tfl_content_code(ro)), collapse = "\n")
  expect_match(code, "risk_title = \"Subjects at risk\"", fixed = TRUE)
})
