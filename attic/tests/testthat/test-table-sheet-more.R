# Moved out of tests/testthat/test-table-sheet-more.R (attic).

test_that("a template's hierarchy (ae_max_grade) comes back whole", {
  skip_if_not_installed("rtfreporter")
  d <- t689_study(t689_head)
  s <- tfl_read_study_spec(d)
  o <- tfl_set_report_set(tfl_output("T-mg", "table",
                  template = list(name = "ae_max_grade",
                                  args = list(population = "SAF", hierarchy = c("AEBODSYS", "AEDECOD")))), "SAF")
  b <- suppressMessages(tfl_template_to_spec(o, s))
  hier <- function(x) {
    nz <- Filter(function(it) identical(it$fn, "normalize_ard"), x$content)
    as.character(unlist(nz[[1L]]$args$hierarchy))
  }
  expect_identical(hier(b), c("AEBODSYS", "AEDECOD", "AESEV"))
  suppressMessages(tfl_write_output(b, file.path(d, "spec", "outputs", "T-mg.yml")))
  r <- t689_trip(d)
  expect_identical(hier(tfl_read_outputs(r$to)[["T-mg"]]), c("AEBODSYS", "AEDECOD", "AESEV"))
})
