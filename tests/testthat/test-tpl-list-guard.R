# A list<...> argument a report gives is a sequence of values: never empty,
# no "" or NA entry, not a map where only sequences are declared.  An empty
# field is "not given" (the template's default); "(none)" is !unset.
# Fictional study settings only.

# a t_hierarchy report on ADAE; `...` more arguments (worst_levels = ...)
lg_hier <- function(...) {
  list(id = "X", kind = "table", label = "Records by hierarchy", template = c(list(
    name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A",
    hierarchy = c("AEBODSYS", "AEDECOD")), list(...)))
}

lg_msg <- "Leave worst_levels out for the template's default, or write !unset for none."

test_that("t_hierarchy: worst_levels given empty, with an empty entry or as a map stops", {
  bad <- list(
    blank = list(value = "", why = "an empty entry"),
    blank_in_list = list(value = list(""), why = "an empty entry"),
    blank_line = list(value = c("Body system", ""), why = "an empty entry"),
    empty_list = list(value = list(), why = "an empty list"),
    empty_chr = list(value = character(0), why = "an empty list"),
    na_entry = list(value = c("Body system", NA), why = "an NA entry"),
    map = list(value = list(a = ""), why = "a map"),
    map_of_lines = list(value = list(`- Body system` = "", `- Term` = ""), why = "a map"))
  for (nm in names(bad)) {
    b <- bad[[nm]]
    err <- tryCatch(tfl_template_resolve(lg_hier(worst_levels = b$value)), error = conditionMessage)
    expect_true(is.character(err), info = nm)
    expect_match(err, "tflspec_v1/t_hierarchy's worst_levels is a list (list<string>); the report gives",
                 fixed = TRUE, info = nm)
    expect_match(err, b$why, fixed = TRUE, info = nm)
    expect_match(err, lg_msg, fixed = TRUE, info = nm)
  }
})

test_that("t_hierarchy: the map a rows field writes, read from YAML, stops", {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: X", "kind: table", "label: Records by hierarchy",
               "template:", "  name: tflspec_v1/t_hierarchy", "  from: ADAE",
               "  by: [TRT01A]", "  hierarchy: [AEBODSYS, AEDECOD]",
               "  worst_levels: {'- Body system': '', '- Term': ''}"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f)),
               "the report gives a map (name: value)", fixed = TRUE)
})
