# A series function that makes a whole table (sample_dm_fn) runs in a session
# that has not attached rtfreporter: tfl_content_run() defines the series'
# functions where the packages their program attaches are found (#1057,
# #1437).  Only a fresh R shows it: the test session may have attached them.

test_that("sample_dm_fn's content runs in a fresh R that has not attached rtfreporter", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  d <- as_study(withr::local_tempdir())
  writeLines(c("id: T-DMFN", "kind: table", "label: T-DMFN", "template:",
               "  name: tflspec_v1/sample_dm_fn", "  by: [TRT01A]"),
             file.path(d, "spec", "outputs", "T-DMFN.yml"))
  script <- withr::local_tempfile(fileext = ".R")
  writeLines(c(
    "suppressMessages(library(tflspec))",
    "stopifnot(!\"package:rtfreporter\" %in% search())",
    sprintf("setwd(%s)", deparse(d)),
    "st <- tfl_read_study_spec(\".\")",
    "o <- tfl_resolve_output(tfl_read_output(\"spec/outputs/T-DMFN.yml\"), st)",
    "a <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = \".\", output_id = \"T-DMFN\", save = FALSE)))",
    "a <- a[a$output_id %in% \"T-DMFN\", , drop = FALSE]",
    "p <- suppressWarnings(suppressMessages(tfl_content_run(o, a, study = st)))",
    "cat(if (!is.null(p)) \"RAN\" else \"EMPTY\")"), script)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)),
                                  stdout = TRUE, stderr = TRUE,
                                  env = paste0("R_LIBS=", paste(.libPaths(), collapse = .Platform$path.sep))))
  expect_identical(tail(out, 1L), "RAN", info = paste(out, collapse = "\n"))
})
