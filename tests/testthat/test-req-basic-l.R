# Basic normal-path tests of requirements SR0036, SR0094, SR0117, SR0236 and
# SR0462 (functional spec), named by their IDs.  One check of each
# requirement only; the edges and errors come after the spec settles.
# Fictional data only.

rbl_study <- function() list(settings = list(output_path = "output/tfl"))

# a template of the test series (local_test_series()), its lines
rbl_template <- function(root, name, lines) {
  writeLines(c(paste0("name: ", name), lines),
             file.path(root, "tflspec_test", "templates", paste0(name, ".yml")), useBytes = TRUE)
}

rbl_report <- function(name, content = NULL) {
  r <- list(id = "T-14-1-1", kind = "table", label = "Demographic characteristics",
            template = list(name = paste0("tflspec_test/", name), by = "TRT01A",
                            continuous = list("AGE")))
  if (!is.null(content)) r$content <- content
  r
}

test_that("SR0236 a check: item's args: that names no param of the template stops", {
  root <- local_test_series()
  rbl_template(root, "chk_bad", c(
    "extends: demog", "check:",
    "  - fail: {if: \"{total}\", then: true}", "    message: Total is on.", "    args: [nope]"))
  expect_error(tfl_template_resolve(rbl_report("chk_bad"), study = rbl_study()),
               "check: item 1: args names nope, which is not a param of the template", fixed = TRUE)
  # a param that a template extending it unsets stays allowed
  rbl_template(root, "chk_base", c(
    "extends: demog", "check:",
    "  - fail: {if: \"{total}\", then: true}", "    message: Total is on.",
    "    args: [missing_label, total]"))
  rbl_template(root, "chk_child", c("extends: chk_base", "params:", "  missing_label: !unset"))
  expect_s3_class(tfl_template_resolve(rbl_report("chk_child"), study = rbl_study()), "tfl_output")
})

test_that("SR0094 a later card that sets a !fixed value again is a warning", {
  root <- local_test_series()
  rbl_template(root, "fx_rows", c("extends: demog", "params:", "  max_rows:", "    default: !fixed 20"))
  # no later card: no warning
  expect_no_warning(tfl_template_resolve(rbl_report("fx_rows"), study = rbl_study()))
  # the report's own card
  expect_warning(
    tfl_template_resolve(rbl_report("fx_rows", list(list(plan_paginate_rows = list(max_rows = 10L)))),
                         study = rbl_study()),
    "a later plan_paginate_rows card sets max_rows, which the fixed value (!fixed) of max_rows gives",
    fixed = TRUE)
  # a card of a template later in the chain
  rbl_template(root, "fx_rows2", c("extends: fx_rows", "content:",
                                   "  - plan_paginate_rows: {max_rows: 15}"))
  expect_warning(tfl_template_resolve(rbl_report("fx_rows2"), study = rbl_study()),
                 "a later plan_paginate_rows card sets max_rows", fixed = TRUE)
  # a report that changes the !fixed value itself still stops
  r <- rbl_report("fx_rows")
  r$template$max_rows <- 10L
  expect_error(tfl_template_resolve(r, study = rbl_study()), "max_rows is fixed (!fixed)", fixed = TRUE)
})

test_that("SR0462 a report's series is compared with its series.yml name:, not the folder's", {
  root <- withr::local_tempdir()
  d <- file.path(root, "demo_v1")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  writeLines(c("name: other_v1", "label: Demo"), file.path(d, "series.yml"))
  expect_error(tfl_series_read("demo_v1", dir = root),
               "its series.yml says name: other_v1 (a report's <series>/<template> names the series by its series.yml name:)",
               fixed = TRUE)
  writeLines("label: Demo", file.path(d, "series.yml"))
  expect_error(tfl_series_read("demo_v1", dir = root), "its series.yml writes no name:", fixed = TRUE)
  writeLines(c("name: demo_v1", "label: Demo"), file.path(d, "series.yml"))
  expect_identical(tfl_series_read("demo_v1", dir = root)$name, "demo_v1")
})

test_that("SR0117 a program lists the ADaM it uses by its lower-case name after the study's setup", {
  sp <- tfl_ard_spec(list(
    study = data.frame(key = "id", value = "USUBJID"),
    datasets = data.frame(dataset = c("ADSL", "ADAE"), path = c("data/adam/adsl.rds", "data/adam/adae.rds")),
    populations = data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
    analyses = data.frame(output_id = "T1", analysis_id = "AGE", method = "continuous",
                          population_id = "SAF", by = "TRT01A", variables = "AGE")))
  p <- tfl_ard_program(sp, "T1", date = as.Date("2026-12-20"), generator = "x")
  at <- match("source(\"programs/study_setup.R\")", p)
  expect_identical(p[at + 2L], "adsl <- study$adam$adsl")
  # (only what it uses: no ADAE)
  expect_false(any(grepl("adae", p, fixed = TRUE)))
  # the data catalog keeps its names
  expect_identical(sp$datasets$dataset, c("ADSL", "ADAE"))
  # a program that reads its own data lists none
  p0 <- tfl_ard_program(sp, "T1", study_code = FALSE, date = as.Date("2026-12-20"), generator = "x")
  expect_false(any(grepl("study$adam$", p0, fixed = TRUE)))
})

test_that("SR0036 a report's own cards may carry any id", {
  d <- withr::local_tempdir("reql")
  write_study_yml(d, "study_id: RQ-1")
  suppressMessages(copy_series_templates(d, series = "tflspec_v1"))
  dir.create(file.path(d, "spec", "outputs"))
  f <- file.path(d, "spec", "outputs", "T-S.yml")
  writeLines(c("id: T-S", "kind: table", "label: Summary of Age", "template:",
               "  name: tflspec_v1/t_summary", "  population: SAF", "  by: TRT01A",
               "  continuous: [AGE]", "content:",
               "  - plan_levels: {TRT01A: [Drug X, Control]}", "    id: my_levels_any_name",
               "  - plan_sort: {keys: [label]}", "    id: Zz-9"), f)
  ro <- tfl_resolve_output(tfl_read_output(f), tfl_read_study_spec(d))
  ids <- vapply(ro$content, function(it) as.character(it$id %||% NA), "")
  expect_true(all(c("my_levels_any_name", "Zz-9") %in% ids))
  cs <- suppressWarnings(suppressMessages(tfl_check_spec(d)))
  expect_false(any(grepl("my_levels_any_name|Zz-9", unlist(cs))))
})
