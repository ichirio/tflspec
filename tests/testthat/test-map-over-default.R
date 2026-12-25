# SR0086 (spec 1-8-10-2): for a map argument (value_labels, formats, labels) a report lays only the
# names it writes over the default; the others stay as the default has them.  A name set to `~` or
# `!unset` is taken away alone; a whole argument set to `!unset` goes whole.  An ordered map (`cells`,
# the rows of a statistics block) is the report's alone.

mo_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "advs", "adtte")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "MO-1"))
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# a report of the template resolved
mo_resolve <- function(d, name, args) {
  o <- tfl_output("T-1", "table", label = name, template = list(name = paste0("tflspec_v1/", name), args = args))
  tfl_template_resolve(o, study = d)
}
# the program's text of it
mo_code <- function(d, name, args) paste(tfl_content_code(mo_resolve(d, name, args)), collapse = "\n")
# the names plan_labels gets (none when the report has no such card)
mo_labels_of <- function(r) {
  for (it in unclass(r)[["content"]]) {
    u <- unclass(it)
    if (identical(u[["fn"]], "plan_labels")) return(names(u[["args"]]))
  }
  character()
}

test_that("SR0086: which map arguments a report's names go over (one helper for the resolver and the full form)", {
  d <- tfl_arg_defs(template = "tflspec_v1/t_dm_baseline")
  over <- function(p) .tr_map_over_default(d, match(p, d$name))
  expect_true(over("formats"))      # the series' map
  expect_true(over("value_labels")) # the template's own map
  expect_false(over("cells"))       # ordered: the report's rows alone
  expect_false(over("population"))  # not a map
})

test_that("SR0086: value_labels of the report over the template's default: its other names stay", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- mo_study(withr::local_tempdir())
  expect_setequal(mo_labels_of(mo_resolve(d, "t_by_visit", list(population = "SAF", by = "TRT01A", from = "ADVS", param = "SYSBP"))), "PARAMCD")
  c1 <- mo_resolve(d, "t_by_visit", list(population = "SAF", by = "TRT01A", from = "ADVS", param = "SYSBP",
                                      value_labels = list(AVISIT = list(BASELINE = "Baseline"))))
  expect_setequal(mo_labels_of(c1), c("PARAMCD", "AVISIT"))
  # (t_dm_baseline's four lists)
  c2 <- mo_resolve(d, "t_dm_baseline", list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "AGEGR1", "RACE", "ETHNIC"),
                                         value_labels = list(SEX = list(F = "Female"))))
  expect_setequal(mo_labels_of(c2), c("SEX", "AGEGR1", "RACE", "ETHNIC"))
})

test_that("SR0086: a name set to `~` or `!unset` takes that name away alone; the whole argument `!unset` goes whole", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- mo_study(withr::local_tempdir())
  a <- list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  none <- mo_resolve(d, "t_dm_baseline", c(a, list(value_labels = list(RACE = tfl_unset()))))
  expect_setequal(mo_labels_of(none), c("SEX", "AGEGR1", "ETHNIC"))
  tilde <- mo_resolve(d, "t_dm_baseline", c(a, list(value_labels = list(RACE = NULL, SEX = list(F = "Female")))))
  expect_true(all(c("SEX", "AGEGR1", "ETHNIC") %in% mo_labels_of(tilde)))
  expect_length(mo_labels_of(mo_resolve(d, "t_dm_baseline", c(a, list(value_labels = tfl_unset())))), 0L)
  # (written in the report file: `RACE: ~` and `!unset`)
  for (word in c("~", "!unset")) {
    f <- file.path(d, "spec", "outputs", "MO-Y.yml")
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
    writeLines(c("id: MO-Y", "kind: table", "label: y", "template:", "  name: tflspec_v1/t_dm_baseline", "  population: SAF",
                 "  by: TRT01A", "  continuous: [AGE]", "  categorical: [SEX, AGEGR1, RACE, ETHNIC]", "  value_labels:",
                 paste0("    RACE: ", word), "    SEX: {F: Female}"), f)
    y <- tfl_template_resolve(tfl_read_output(f), study = d)
    expect_setequal(mo_labels_of(y), c("SEX", "AGEGR1", "ETHNIC"))
  }
})

test_that("SR0086: `cells`, an ordered map, is the report's alone", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- mo_study(withr::local_tempdir())
  a <- list(population = "SAF", by = "TRT01A", continuous = "AGE")
  full <- mo_code(d, "t_summary", a)
  expect_match(full, "Mean (SD)", fixed = TRUE)
  own <- mo_code(d, "t_summary", c(a, list(cells = list(n = "{N}"))))
  expect_false(grepl("Mean (SD)", own, fixed = TRUE))
})

test_that("SR0086, SR1289: formats of a template's own map (t_survival): a report's one format keeps the others, in the full form too", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- mo_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  mk <- function(args) tfl_output("T-1", "table", label = "s", template = list(name = "tflspec_v1/t_survival", args = args))
  dft <- tfl_arg_defs(template = "tflspec_v1/t_survival")
  all_names <- names(dft$default[[match("formats", dft$name)]])
  expect_gt(length(all_names), 1L)
  full <- tfl_report_params(mk(list(formats = list(hr = 3))), st, "full")
  fm <- full$template$args$formats
  expect_setequal(names(fm), all_names)
  expect_equal(as.numeric(fm$hr), 3)
  # (read again: the same value as the short report's)
  r1 <- tfl_template_resolve(mk(list(formats = list(hr = 3), param = "OS", population = "SAF", by = "TRT01A")), study = d)
  r2 <- tfl_template_resolve(mk(utils::modifyList(full$template$args, list(param = "OS", population = "SAF", by = "TRT01A"))), study = d)
  expect_identical(paste(tfl_content_code(r1), collapse = "\n"), paste(tfl_content_code(r2), collapse = "\n"))
})

test_that("SR0086: `value_labels: {}` adds nothing (the labels stay), `!unset` gives the bare codes and the same numbers", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- mo_study(withr::local_tempdir())
  a <- list(population = "SAF", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "AGEGR1"))
  empty <- mo_resolve(d, "t_dm_baseline", c(a, list(value_labels = list())))
  expect_setequal(mo_labels_of(empty), c("SEX", "AGEGR1"))
  bare <- mo_resolve(d, "t_dm_baseline", c(a, list(value_labels = tfl_unset())))
  expect_length(mo_labels_of(bare), 0L)
  # (the program is the same but for the labels: the numbers do not change)
  cut <- function(r) {
    x <- tfl_content_code(r)
    x[!grepl("SEX|AGEGR1|plan_labels", x)]
  }
  expect_identical(cut(bare), cut(empty))
})
