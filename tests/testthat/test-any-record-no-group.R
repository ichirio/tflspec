# The subjects with a record (ANY_RECORD, SR1275) of a table whose columns are
# no group of the subjects: BIGN written `by: []` (the check's own advice for
# an analysis with no columns) is no group of ANY_RECORD's.

test_that("SR1275: BIGN with `by: []` (no columns): ANY_RECORD counts by BIGN's variable, not by the stored (none)", {
  a <- data.frame(
    output_id = "R1",
    analysis_id = c("BIGN", "SHIFT"),
    method = "categorical",
    data = c("adsl_sub", "rec_sub"),
    population_id = "SAF",
    variables = c("TRT01A", "BTOXGR_GP"),
    by = c("(none)", "TRT01A"),
    statistics = "n | N | p",
    parent = NA_character_,
    type = NA_character_,
    stringsAsFactors = FALSE)
  outs <- list(list(id = "R1", kind = "table"))
  tabs <- data.frame(output_id = "R1", cols = "ATOXGR_GP", stringsAsFactors = FALSE)
  r <- tflspec:::.any_record_rows(a, outs, NULL, tabs)
  any_rec <- r[r$analysis_id %in% "ANY_RECORD", , drop = FALSE]
  expect_identical(nrow(any_rec), 1L)
  # (the groups of BIGN's variable; neither (none) nor the table's column, which is no subject's)
  expect_identical(any_rec$by, "TRT01A")
  # (the same with a BIGN that has a group: it comes first, as before)
  a$by[1L] <- "SITEID"
  r2 <- tflspec:::.any_record_rows(a, outs, NULL, tabs)
  expect_identical(r2$by[r2$analysis_id %in% "ANY_RECORD"], "SITEID | TRT01A")
})
