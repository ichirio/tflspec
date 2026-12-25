# The series functions that make a whole table (sample_dm_fn, sample_shift_fn) run in a session
# that has not attached rtfreporter: tfl_content_run() defines the series'
# functions where the packages their program attaches are found (#1057,
# #1437).  Only a fresh R shows it: the test session may have attached them.

test_that("sample_dm_fn's and sample_shift_fn's ARD and content run in a fresh R that has not attached rtfreporter", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  d <- as_study(withr::local_tempdir())
  out_dir <- file.path(d, "spec", "outputs")
  writeLines(c("id: T-DMFN", "kind: table", "label: T-DMFN", "template:",
               "  name: tflspec_v1/sample_dm_fn", "  by: [TRT01A]"), file.path(out_dir, "T-DMFN.yml"))
  writeLines(c("id: T-SHFN", "kind: table", "label: T-SHFN", "template:",
               "  name: tflspec_v1/sample_shift_fn", "  by: [TRT01A]", "  conditions:",
               "    - {analysis_id: SH_ALT, param: ALT}"), file.path(out_dir, "T-SHFN.yml"))
  script <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "suppressMessages(library(tflspec))",
    "stopifnot(!\"package:rtfreporter\" %in% search())",
    sprintf("setwd(%s)", deparse(d)),
    "st <- tfl_read_study_spec(\".\")",
    "for (id in c(\"T-DMFN\", \"T-SHFN\")) {",
    "  o <- tfl_resolve_output(tfl_read_output(file.path(\"spec\", \"outputs\", paste0(id, \".yml\"))), st)",
    "  a <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = \".\", output_id = id, save = FALSE)))",
    "  a <- a[a$output_id %in% id, , drop = FALSE]",
    "  p <- suppressWarnings(suppressMessages(tfl_content_run(o, a, study = st)))",
    "  cat(id, if (!is.null(p)) \"RAN\" else \"EMPTY\", \"\\n\")",
    "}"), script)
  # (system2(env = ) is Unix-only)
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)),
                                  stdout = TRUE, stderr = TRUE))
  expect_identical(grep(" (RAN|EMPTY) *$", out, value = TRUE), c("T-DMFN RAN ", "T-SHFN RAN "),
                   info = paste(out, collapse = "\n"))
})
