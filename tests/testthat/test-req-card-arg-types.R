# Requirement test of the SPEC files' keys (spec chapter 9): a card's
# argument is checked against the function dictionary's type.  The study is
# the package's sample YAML study (inst/extdata/spec-yaml), copied here.

test_that("SR0009 tfl_check_spec() reports a card argument of a type the dictionary does not give as an error", {
  d <- withr::local_tempdir("reqargs")
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  l <- readLines(f, warn = FALSE)
  check <- function(card) {
    writeLines(append(l, card, after = grep("^content:", l)[1L]), f)
    p <- suppressWarnings(suppressMessages(tfl_check_spec(d, adam = FALSE)))
    p[p$output_id %in% "T-14-1-1" & p$part == "content", , drop = FALSE]
  }
  # plan_total(label =) takes a string: a map is an error row naming the card and argument
  p <- check("  - plan_total: {label: {x: 1}}")
  r <- p[p$item == "plan_total(label)", , drop = FALSE]
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_match(r$message, "is a map; it takes string", fixed = TRUE)
  # the type it takes: no row of the argument
  p <- check("  - plan_total: {label: Total}")
  expect_false("plan_total(label)" %in% p$item)
})
