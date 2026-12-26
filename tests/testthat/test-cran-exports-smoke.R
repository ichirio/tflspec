# One call of each main exported function that no other file of the CRAN set
# calls (tools/cran-exports.R names what is missing): on its example's input,
# the result's shape only; the tests of each are in the files that run in our
# own CI.  The list is tests/testthat/cran-files.txt.

test_that("tfl_content_source(), tfl_study_refs(): what a report's own code reads", {
  o <- tfl_output("L-1", "listing", template = NULL,
                  data = list(source = "dataset", data = "adae_sub"),
                  ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE"))))
  expect_true(length(tfl_content_source(o)) > 0L)
  o <- tfl_output("T-1", "table", template = NULL,
    codelists = list(SEX = list(list = "SEX"),
                     AGEGR1 = list(list = "AGEGR1", codes = list(">=65", "<65"))),
    content = list(tfl_item("plan_labels", list(RACE = tfl_r("study$codelists$RACE")))))
  expect_true(length(tfl_study_refs(o)) > 0L)
})

test_that("tfl_check_groups(), tfl_choice_sources(): a group left, the choices a parameter has", {
  d <- data.frame(ARM = c("A", "B"), AVAL = 1:2)
  expect_identical(tfl_check_groups(d, "ARM"), d)
  expect_error(tfl_check_groups(d[1, ], "ARM", why = "Take hr out of summary_stats."), "hr")
  expect_true(length(tfl_choice_sources()$word) > 0L)
})

test_that("tfl_check_findings(), tfl_check_key(): the findings of the shipped sample SPEC, keyed", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  skip_if(!nzchar(d))
  x <- suppressWarnings(suppressMessages(tfl_check_findings(d)))
  expect_true(is.data.frame(x) || is.list(x))
  expect_true(length(suppressWarnings(tfl_check_key(d))) >= 0L)
})

test_that("rate_plot(): the percentages beside the risk difference, from an ARD", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  arms <- c("Drug X", "Control")
  row <- function(id, g1, lvl, term, s, v) data.frame(analysis_id = id, group1 = g1, group1_level = lvl,
    variable = if (id == "BIGN") "TRT01A" else "AEDECOD", variable_level = if (id == "BIGN") lvl else term,
    stat_name = s, stat = v, stringsAsFactors = FALSE)
  ard <- rbind(
    row("BIGN", NA, arms[1], NA, "n", 10), row("BIGN", NA, arms[2], NA, "n", 10),
    do.call(rbind, lapply(c("A", "B"), function(t) rbind(
      row("RATE", "TRT01A", arms[1], t, c("n", "N", "p"), c(2, 10, 0.2)),
      row("RATE", "TRT01A", arms[2], t, c("n", "N", "p"), c(3, 10, 0.3)),
      row("RD_RATE", NA, NA, t, c("estimate", "conf.low", "conf.high"), c(-0.1, -0.3, 0.1))))))
  g <- rate_plot(ard, list(row_var = "AEDECOD", ref_group = "Control", compare = "Drug X"))
  expect_s3_class(g, "ggplot")
})

test_that("forest_hr(): a row a condition, from the hazard ratios' ARD rows", {
  skip_if_not_installed("ggplot2", "3.5.2")
  one <- function(sub, lvl, arm, st) data.frame(
    analysis_id = "HR", group1 = "subgroup", group1_level = sub, group2 = "subgroup_lvl", group2_level = lvl,
    variable = "TRT01A", variable_level = arm, stat_name = names(st), stat = unname(st),
    stringsAsFactors = FALSE)
  hr <- rbind(one("ALL", "ALL", "Control", c(n_obs = 20, n_event = 16)),
              one("ALL", "ALL", "Drug X", c(estimate = 0.8, conf.low = 0.5, conf.high = 1.25, n_obs = 20, n_event = 14)))
  p <- forest_hr(hr)
  expect_s3_class(p, "ggplot")
  expect_identical(nrow(p$data), 1L)
})

