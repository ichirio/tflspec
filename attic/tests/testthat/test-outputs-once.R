# Moved out of tests/testthat/test-outputs-once.R (attic).

# The study's reports read once for a pass over its reports (R/outputs_once.R):
# the build check reads them once, not again in each report's ARD build

oo_study <- function(ids) {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "OO-1")
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  for (id in ids) {
    tfl_write_output(tfl_set_report_set(tfl_output(id, "table", label = "Demographics",
                                template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE",
                                                                            categorical = "SEX"))), "SAF"),
                     file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  d
}


test_that("the build check reads the study's reports once for N reports", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- oo_study(c("T-1", "T-2", "T-3"))
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  read <- tflspec:::.read_outputs_files
  n <- 0L
  local_mocked_bindings(.read_outputs_files = function(...) {
    n <<- n + 1L
    read(...)
  })
  b <- suppressWarnings(tflspec:::.check_build_rows(outs, st))
  expect_identical(nrow(b[b$level == "error", ]), 0L)
  expect_identical(n, 1L)
  # (the whole check with its builds: as many reads for three reports as
  # for one)
  n <- 0L
  suppressWarnings(tfl_check_spec(d, output_id = "T-1", build = TRUE))
  n1 <- n
  n <- 0L
  p <- suppressWarnings(tfl_check_spec(d, build = TRUE))
  expect_identical(nrow(p[p$level == "error", ]), 0L)
  expect_identical(n, n1)
  expect_lt(n, 3L)
  # (outside a pass, each call reads)
  n <- 0L
  tfl_read_outputs(d)
  tfl_read_outputs(d)
  expect_identical(n, 2L)
})

test_that("a read kept in the pass gives its warnings again on each use", {
  skip_if_not_installed("haven")
  d <- oo_study("T-1")
  read <- tflspec:::.read_outputs_files
  n <- 0L
  local_mocked_bindings(.read_outputs_files = function(...) {
    n <<- n + 1L
    warning("a read's warning", call. = FALSE)
    read(...)
  })
  w <- character()
  pass <- function() {
    if (tflspec:::.outputs_once_open()) on.exit(tflspec:::.outputs_once_close(), add = TRUE)
    list(tfl_read_outputs(d), tfl_read_outputs(d))
  }
  x <- withCallingHandlers(pass(),
                           warning = function(c) {
                             w <<- c(w, conditionMessage(c))
                             invokeRestart("muffleWarning")
                           })
  expect_identical(n, 1L)
  expect_identical(w, rep("a read's warning", 2L))
  expect_identical(x[[1L]], x[[2L]])
  expect_named(x[[1L]], "T-1")
})
