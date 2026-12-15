# A report's `analysis:` is the list of its analyses, as a template's (spec
# 2-8, 3-1).  The map `{analyses: [...]}` is an old form and
# stops (tflspec#1156); any other value stops -- a list was dropped before, with no
# word.

al_write <- function(text) {
  f <- tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "label: Demographics",
               "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}", text), f)
  f
}

al_items <- c(
  "  - {id: BIGN, method: categorical, data: adsl_sub, variables: [TRT01A]}",
  "  - {id: AGE, method: continuous, data: adsl_sub, by: [TRT01A], variables: [AGE]}")

test_that("a report's analysis: is its list; the map of only analyses: is an old form (SR0120)", {
  as_list <- al_write(c("analysis:", al_items))
  as_map <- al_write(c("analysis:", "  analyses:", paste0("  ", al_items)))
  on.exit(unlink(c(as_list, as_map)), add = TRUE)
  a <- tfl_read_output(as_list)
  expect_identical(vapply(a$ard$analyses, function(x) x$id, ""), c("BIGN", "AGE"))
  expect_error(tfl_read_output(as_map), class = "tflspec_old_form")
  # (a file writes it back in the one form the readers know)
  out <- tempfile(fileext = ".yml")
  on.exit(unlink(out), add = TRUE)
  tfl_write_output(a, out)
  expect_identical(tfl_read_output(out)$ard, a$ard)
})

test_that("an analysis: that is neither the list of analyses nor the map stops, naming the form", {
  for (bad in list(c("analysis: AGE"),
                   c("analysis:", "  - AGE", al_items[1L]))) {
    f <- al_write(bad)
    expect_error(tfl_read_output(f), "the list of the report's analyses", fixed = TRUE)
    unlink(f)
  }
})

test_that("the template fold reads the list form (the map stops)'s rows over its template's", {
  own <- list(list(id = "EXTRA", method = "categorical", data = "adsl_sub", variables = list("SEX")))
  rep <- function(an) {
    list(id = "T-1", kind = "table", label = "Demographics",
         template = list(name = "tflspec_v1/tflspec_summary", population = "SAF",
                         by = "TRT01A", categorical = list("SEX")),
         analysis = an)
  }
  a <- tfl_template_resolve(rep(own), study = list(settings = list()))
  expect_error(tfl_template_resolve(rep(list(analyses = own)), study = list(settings = list())),
               class = "tflspec_old_form")
  expect_true("EXTRA" %in% vapply(a$ard$analyses, function(x) x$id %||% NA_character_, ""))
  expect_error(tfl_template_resolve(rep("SEX"), study = list(settings = list())),
               "the list of the report's analyses", fixed = TRUE)
})
