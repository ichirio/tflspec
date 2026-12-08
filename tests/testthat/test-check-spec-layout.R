# tfl_check_spec(): the by an analysis's method takes, and a table's widths and
# cells as its template's style resolves them (R/ard_spec.R, R/check_spec_layout.R)

lay_study <- function() {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  tfl_ai_study_init(d, adam = "adam", study_id = "LAY-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# a table of the standard styles (standard_letter + standard_table_style), its analyses and content as given
lay_check <- function(d, analyses = list(), content = list(), id = "T-1") {
  o <- tfl_output(id, "table", label = "Layout", common = list(population = "SAF"),
                  template = list(name = c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style")),
                  ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
                             analyses = analyses),
                  content = content)
  tfl_write_output(o, file.path(d, "spec", "outputs", paste0(id, ".yml")))
  tfl_check_spec(d, id)
}

lay_an <- function(id, method, ...) {
  utils::modifyList(list(id = id, method = method, data = "adsl_sub", variables = "AGE"), list(...))
}

test_that("method_takes_by: TRUE with a by, FALSE with none, NA for an unknown function", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  expect_true(tflspec:::.method_takes_by("categorical"))
  expect_true(tflspec:::.method_takes_by("chisq"))
  expect_false(tflspec:::.method_takes_by("anova"))
  expect_false(tflspec:::.method_takes_by("total_n"))
  expect_false(tflspec:::.method_takes_by("oneway"))
  expect_true(is.na(tflspec:::.method_takes_by("no_such_method_zz")))
})

test_that("by rule: a method that takes no by and writes one is an error; one with none is not asked for it", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  d <- lay_study()
  cols <- list(tfl_item("table_plan", list(cols = "TRT01A", rows = "variable")))
  hit <- function(p, what) p[p$part == "ard" & grepl(what, p$message, fixed = TRUE), , drop = FALSE]
  # (a) anova and total_n write by: [TRT01A]
  for (a in list(lay_an("AGE", "anova", by = "TRT01A", args = list(x = tfl_r("lm(AGE ~ TRT01A, data = data)"))),
                 lay_an("N", "total_n", by = "TRT01A"))) {
    p <- lay_check(d, list(a), cols)
    r <- hit(p, "takes no `by`")
    expect_identical(nrow(r), 1L, info = a$method)
    expect_identical(r$level, "error")
    expect_match(r$message, "write by: []", fixed = TRUE)
  }
  # (b) oneway with no by: not asked for one
  p <- lay_check(d, list(lay_an("AGE", "oneway", args = list(x = tfl_r("lm(AGE ~ TRT01A, data = data)")))), cols)
  expect_identical(nrow(hit(p, "no `by`, in a table whose columns are")), 0L)
  # (c) categorical with no by: still asked
  p <- lay_check(d, list(lay_an("SEX", "categorical", variables = "SEX")), cols)
  expect_identical(nrow(hit(p, "no `by`, in a table whose columns are")), 1L)
})

test_that("layout check: plan_compare's column needs a width in plan_columns (R/check_spec_layout.R)", {
  skip_if_not_installed("haven")
  d <- lay_study()
  an <- list(lay_an("SEX", "categorical", by = "TRT01A", variables = "SEX"))
  mk <- function(widths) list(
    tfl_item("table_plan", list(cols = "TRT01A", rows = "variable")),
    tfl_item("plan_compare", list(`p-value` = "{pvalue:.3f}")),
    tfl_item("plan_columns", list(widths = widths)))
  p <- lay_check(d, an, mk(list(row_label = 3, .values = 1.4)))
  r <- p[p$item == "plan_columns(widths$p-value)", ]
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_match(r$message, "plan_compare() adds", fixed = TRUE)
  p <- lay_check(d, an, mk(list(row_label = 3, .values = 1.4, `p-value` = 1)))
  expect_identical(sum(p$item == "plan_columns(widths$p-value)"), 0L)
})

test_that("layout check: row keys are folded into the stub; widths for them are no columns (R/check_spec_layout.R)", {
  skip_if_not_installed("haven")
  d <- lay_study()
  an <- list(lay_an("SEX", "categorical", by = "TRT01A", variables = "SEX"))
  p <- lay_check(d, an, list(
    tfl_item("table_plan", list(cols = "TRT01A", rows = list(measure = "PARAMCD", time = "AVISIT"))),
    tfl_item("plan_columns", list(widths = list(measure = 2, time = 2, .values = 1)))))
  r <- p[p$item == "plan_columns(widths$row_label)", ]
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_match(r$message, "'row_label'", fixed = TRUE)
  expect_match(r$message, "'measure', 'time'", fixed = TRUE)
  expect_match(r$message, "folded into it", fixed = TRUE)
})

test_that("layout check: plan_cells with no entry for the kind of row the analyses make (R/check_spec_layout.R)", {
  skip_if_not_installed("haven")
  d <- lay_study()
  an <- list(lay_an("AGE", "continuous", by = "TRT01A"))
  cols <- tfl_item("table_plan", list(cols = "TRT01A", rows = "variable"))
  p <- lay_check(d, an, list(cols))
  r <- p[p$item == "plan_cells", ]
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_match(r$message, "no entry for this report's rows, which are continuous", fixed = TRUE)
  p <- lay_check(d, an, list(cols, tfl_item("plan_cells", list(continuous = "{mean:.1f}"))))
  expect_identical(sum(p$item == "plan_cells"), 0L)
})

# an ARD program that stops names the analysis it stopped in: the first
# top-level object not made, an analysis's `.ard_<id>` under its `# <id>` line
test_that(".ard_stopped_at() names the analysis whose call stopped, not a data step", {
  code <- c("adsl <- read_data('adsl')", "", "# AGE: Age", ".ard_age <- adsl |>", "  ard_summary()",
            "", "# DOSE", "# (and the Total column: the same call without `by`)",
            ".ard_dose <- cardx::ard_car_anova(", "  by = TRTP", ")", "ard <- bind_items(.ard_age, .ard_dose)")
  e <- new.env()
  assign("adsl", 1, envir = e)
  assign(".ard_age", 1, envir = e)
  expect_identical(tflspec:::.ard_stopped_at(code, e), "DOSE")
  # a data step that stopped: no analysis
  expect_null(tflspec:::.ard_stopped_at(code, new.env()))
})
