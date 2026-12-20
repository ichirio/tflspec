siera_df <- function(...) {
  rows <- list(...)
  cols <- unique(unlist(lapply(rows, names)))
  as.data.frame(lapply(stats::setNames(cols, cols), function(cn)
    vapply(rows, function(r) as.character(r[[cn]] %||% NA), "")),
    stringsAsFactors = FALSE)
}

siera_spec <- function() {
  s <- list(
    study = siera_df(list(key = "id", value = "USUBJID")),
    datasets = siera_df(list(dataset = "ADSL", path = "adam/ADSL.rds"),
                        list(dataset = "ADAE", path = "adam/ADAE.rds")),
    populations = siera_df(list(population_id = "SAF", dataset = "ADSL",
                                where = "SAFFL == \"Y\"")),
    analyses = siera_df(
      list(output_id = "DM", analysis_id = "BIGN", method = "categorical",
           population_id = "SAF", variables = "TRT01A"),
      list(output_id = "DM", analysis_id = "AGE", method = "continuous",
           population_id = "SAF", by = "TRT01A", variables = "AGE"),
      list(output_id = "DM", analysis_id = "CAT", method = "categorical",
           population_id = "SAF", by = "TRT01A",
           variables = "AGEGR1 | SEX | RACE"),
      list(output_id = "DM", analysis_id = "PCHI", method = "chisq",
           population_id = "SAF", by = "TRT01A", variables = "SEX"),
      list(output_id = "DM", analysis_id = "PT", method = "ttest",
           population_id = "SAF", by = "TRT01A", variables = "AGE"),
      list(output_id = "T-AE", analysis_id = "TEAE", method = "hierarchical",
           dataset = "ADAE", population_id = "SAF",
           where = "TRTEMFL == \"Y\"", by = "TRTA",
           variables = "AEBODSYS | AEDECOD", args = "over_variables = TRUE"),
      list(output_id = "CI", analysis_id = "BIGN", method = "categorical",
           population_id = "SAF", variables = "TRT01A"),
      list(output_id = "CI", analysis_id = "SEX", method = "proportion_ci",
           population_id = "SAF", by = "TRT01A", variables = "SEX",
           args = "method = \"wilson\""),
      list(output_id = "CI", analysis_id = "RACE", method = "proportion_ci",
           population_id = "SAF", by = "TRT01A", variables = "RACE",
           args = "method = \"wilson\"")))
  s$analyses$purpose <- "SECONDARY OUTCOME MEASURE"
  for (n in names(.ard_spec_sheets)) {
    for (c in .ard_spec_sheets[[n]]) {
      if (!c %in% names(s[[n]])) s[[n]][[c]] <- NA_character_
    }
    s[[n]] <- s[[n]][.ard_spec_sheets[[n]]]
  }
  tfl_ard_spec(s)
}

test_that("the siera profile is runnable metadata and still CDISC ARS", {
  ars <- tfl_ars(siera_spec(), profile = "siera")
  expect_identical(attr(ars, "profile"), "siera")
  ids <- vapply(ars$analyses, `[[`, "", "id")
  # siera makes R names of ids
  expect_false(any(grepl("[^A-Za-z0-9_]", c(ids, vapply(ars$outputs, `[[`,
                                                         "", "id")))))
  expect_true("T_AE" %in% vapply(ars$outputs, `[[`, "", "id"))
  # each output's subject count first
  lc <- ars$mainListOfContents$contentsList$listItems
  firsts <- vapply(lc, function(z) z$sublist$listItems[[1L]]$analysisId, "")
  expect_true(all(grepl("BIGN", firsts)))
  # the list of outputs siera reads
  expect_identical(
    vapply(ars$otherListsOfContents[[1L]]$contentsList$listItems, `[[`, "",
           "outputId"), c("DM", "T_AE", "CI"))
  # every method runs: a code template for siera
  for (m in ars$methods) {
    expect_identical(m$codeTemplate$context, "R (siera)")
    expect_false(grepl("opid", m$codeTemplate$code))
  }
  # a proportion with its CI is an analysis of the variable, by arm only
  ci <- Filter(function(a) a$id == "An_CI_SEX", ars$analyses)[[1L]]
  expect_identical(ci$variable, "SEX")
  expect_length(ci$orderedGroupings, 1L)
  # what siera cannot run is left out, and said
  expect_false("An_DM_PT" %in% ids)
  un <- tfl_ars_unmapped(ars)
  expect_true(any(un$where == "DM / PT" & un$item == "method"))
  # a hierarchy's second level: the pairs in the data
  m <- Filter(function(m) m$id == "Mth_nested3", ars$methods)
  expect_length(m, 1L)
  expect_match(m[[1L]]$codeTemplate$code, "semi_join", fixed = TRUE)
  # nothing in the way of siera, nor of CDISC
  expect_identical(nrow(tfl_check_ars(ars, schema = FALSE)), 0L)
  skip_if_not_installed("jsonvalidate")
  expect_identical(nrow(tfl_check_ars(ars)), 0L)
})

test_that("what siera needs beyond the model is checked", {
  sp <- siera_spec()
  sp$analyses <- sp$analyses[sp$analyses$output_id == "CI" &
                               sp$analyses$analysis_id != "RACE", ]
  sp$populations$where <- "SAFFL == \"Y\" & AGE >= 18"
  ars <- tfl_ars(sp, profile = "siera")
  ck <- tfl_check_ars(ars, schema = FALSE)
  expect_true(any(ck$field == "condition"))
  # the profile leaves out the output siera cannot run, and says why (#239);
  # a file written elsewhere is still checked for it
  un <- tfl_ars_unmapped(ars)
  expect_true(any(un$item == "siera" & grepl("third analysis", un$reason, fixed = TRUE)))
  expect_length(ars$outputs, 0L)
  ck2 <- tfl_check_ars(tfl_ars(sp), schema = FALSE, profile = "siera")
  expect_true(any(ck2$field == "analyses" & grepl("three", ck2$problem)))
  # the same model checked as cdisc has no such rows
  expect_false(any(tfl_check_ars(ars, schema = FALSE,
                                 profile = "cdisc")$field == "analyses"))
})

test_that("the siera profile leaves out what siera cannot run, so the file runs (#239)", {
  sp <- siera_spec()
  dm <- sp$analyses$output_id == "DM"
  # a Total column: the analysis again without its by -- no grouping
  sp$analyses$overall[sp$analyses$output_id == "DM" & sp$analyses$analysis_id == "AGE"] <- "TRUE"
  ars <- tfl_ars(sp, profile = "siera")
  un <- tfl_ars_unmapped(ars)
  why <- un$reason[un$item == "siera" & un$where == "DM"]
  expect_match(why, "an analysis without a grouping", fixed = TRUE)
  expect_false("DM" %in% vapply(ars$outputs, `[[`, "", "id"))
  # the CDISC profile keeps it
  expect_true("DM" %in% vapply(tfl_ars(sp)$outputs, `[[`, "", "id"))
  # a grouping on a column its dataset does not have: with `columns` only
  sp <- siera_spec()
  adae_cols <- c("USUBJID", "TRTEMFL", "AEBODSYS", "AEDECOD")   # no TRTA
  a1 <- tfl_ars(sp, profile = "siera")
  expect_false(any(tfl_ars_unmapped(a1)$where == "T-AE" & tfl_ars_unmapped(a1)$item == "siera"))
  a2 <- tfl_ars(sp, profile = "siera", columns = list(ADAE = adae_cols))
  u2 <- tfl_ars_unmapped(a2)
  expect_match(u2$reason[u2$item == "siera" & u2$where == "T-AE"], "ADAE.TRTA", fixed = TRUE)
})
