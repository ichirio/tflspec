# tflspec#1462 points 6 and 7: a column is put in the order of its numeric
# partner (AVISIT by AVISITN) whether or not the program names it, when the
# pair is one to one; and the any row of a hierarchy counts a subject whose
# record has no term.

op_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

test_that("order_levels(): a column with a numeric partner is in its order, named or not", {
  e <- op_env()
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12", "Week 8", "Week 4"),
                  AVISITN = c(4, 0, 12, 8, 4),
                  PARAM = c("ALT", "AST", "ALT", "AST", "ALT"), PARAMN = c(2, 1, 2, 1, 2),
                  EOSSTT = c("B", "A", "B", "A", "B"), stringsAsFactors = FALSE)
  r <- e$order_levels(d)
  expect_identical(levels(r$AVISIT), c("Baseline", "Week 4", "Week 8", "Week 12"))
  expect_identical(levels(r$PARAM), c("AST", "ALT"))
  # no partner: as it was
  expect_identical(r$EOSSTT, d$EOSSTT)
  # a code list wins
  r2 <- e$order_levels(d, AVISIT = c("Week 4", "Week 8", "Week 12", "Baseline"))
  expect_identical(levels(r2$AVISIT), c("Week 4", "Week 8", "Week 12", "Baseline"))
})

test_that("a partner that is not one to one, or has a missing number, leaves the order and says so", {
  e <- op_env()
  d <- data.frame(AVISIT = c("Week 4", "Baseline", "Week 12", "Week 8"),
                  AVISITN = c(4, 0, 4, 8), stringsAsFactors = FALSE)
  expect_message(r <- e$order_levels(d), "AVISIT is not put in the order of AVISITN")
  expect_identical(r$AVISIT, d$AVISIT)
  d$AVISITN <- c(4, 0, 12, NA)
  expect_message(r <- e$order_levels(d), "not one number")
  expect_identical(r$AVISIT, d$AVISIT)
  # a number with two texts
  d$AVISITN <- c(4, 0, 12, 12)
  expect_message(e$order_levels(d), "not one number")
})

test_that("the any row counts a subject whose only record has no term", {
  skip_if_not_installed("cards")
  e <- op_env()
  ae <- data.frame(USUBJID = c("S1", "S2", "S3", "S4"), TRT = c("A", "A", "B", "B"),
                   SOC = c("X", NA, "X", "Y"), PT = c("x1", NA, "x1", "y1"),
                   stringsAsFactors = FALSE)
  den <- data.frame(USUBJID = paste0("S", 1:5), TRT = c("A", "A", "B", "B", "B"), stringsAsFactors = FALSE)
  ard <- e$ard_hierarchical_or_none(ae, by = "TRT", variables = c("SOC", "PT"), id = "USUBJID",
                                    denominator = den, over_variables = TRUE)
  ov <- ard[ard$variable %in% "..ard_hierarchical_overall.." & ard$stat_name == "n", ]
  n <- vapply(ov$stat, function(z) z[[1L]], 0)
  names(n) <- vapply(ov$group1_level, function(z) as.character(z[[1L]]), "")
  # arm A: S1 and S2 (S2's term is missing); arm B: S3, S4
  expect_identical(n[["A"]], 2)
  expect_identical(n[["B"]], 2)
  # the SOC rows are as cards gives them: S2 is in none
  soc <- ard[ard$variable %in% "SOC" & ard$stat_name == "n", ]
  expect_identical(sum(vapply(soc$stat, function(z) z[[1L]], 0)), 3)
})

test_that("the data check names a partner that is not one to one", {
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  haven::write_xpt(data.frame(USUBJID = c("A", "B"), TRT01A = c("X", "Y"), TRT01AN = 1:2,
                              AVISIT = c("W4", "W8"), AVISITN = c(4, 4), stringsAsFactors = FALSE),
                   file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "OP-1")
  o <- tfl_output("T-1", "table", label = "t", template = list(name = "tflspec_v1/t_summary",
        args = list(population = "ALL", by = list("TRT01A"), continuous = list("AVISITN"))))
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  copy_series_templates(d, series = "tflspec_v1")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-1.yml"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  row <- ck[ck$item == "data ADSL AVISIT", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$level, "warning")
  expect_match(row$message, "not one to one", fixed = TRUE)
})
