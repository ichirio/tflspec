# Special cases of the shipped templates on difficult data (#1462): a subject
# with no group, a Total column with such a subject, a sample's totals and
# column order.

tc_study <- function(root, series = "tflspec_v1/t_pk_conc") {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  set.seed(3)
  n <- 12
  adsl <- data.frame(STUDYID = "DMY-001", USUBJID = sprintf("DMY-%03d", seq_len(n)),
                     TRT01A = rep(c("Placebo", "Drug 10"), n / 2), SAFFL = "Y",
                     SEX = rep(c("F", "M"), each = n / 2), stringsAsFactors = FALSE)
  adsl$TRT01A[n] <- NA_character_
  pc <- merge(adsl[c("USUBJID", "TRT01A")],
              data.frame(PARAMCD = "DRUGX", ATPT = c("1 hr", "2 hr"), ATPTN = 1:2, stringsAsFactors = FALSE))
  pc$AVAL <- round(stats::runif(nrow(pc), 1, 9), 2)
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(pc, file.path(d, "adam", "adpc.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "TC-1"))
  suppressMessages(copy_series_templates(d, series))
  d
}

tc_run <- function(d, id, lines) {
  writeLines(c(paste("id:", id), "kind: table", "label: x", "template:", lines),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  msgs <- character()
  withCallingHandlers(
    tfl_run_output(id, dir = d),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  msgs
}

test_that("#1462 point 2: t_pk_conc leaves a subject with no group out, with one message", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir())
  msgs <- tc_run(d, "T-1", c("  name: tflspec_v1/t_pk_conc", "  population: SAF", "  from: ADPC",
                             "  by: [TRT01A]", "  across: ATPT"))
  expect_equal(sum(grepl("1 subject(s) with no TRT01A left out", msgs, fixed = TRUE)), 1L)
})

test_that("#1462 point 2: t_listing_summary leaves a subject with no group out, with one message", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tc_study(withr::local_tempdir(), "tflspec_v1/t_listing_summary")
  msgs <- tc_run(d, "T-2", c("  name: tflspec_v1/t_listing_summary", "  population: SAF", "  from: ADPC",
                             "  by: [TRT01A]", "  param_var: PARAMCD", "  across: ATPT"))
  expect_equal(sum(grepl("1 subject(s) with no TRT01A left out", msgs, fixed = TRUE)), 1L)
})
