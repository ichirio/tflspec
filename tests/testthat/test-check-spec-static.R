# tfl_check_spec(): the report as written, before any build (#534)

test_that("a cell template in Python's percent form: an error with the tflspec form", {
  o <- list(kind = "table", content = list(
    tfl_item("plan_cells", list(categorical = "{n:.0f} ({p:.1%})"))),
    template = list(name = "shift", args = list(cell = "{n} ({p:.1f%})")))
  p <- .check_static_rows(o, "T1")
  expect_identical(nrow(p), 1L)
  expect_identical(p$level, "error")
  expect_match(p$message, "\"{n:.0f} ({p:.1f%}%)\"", fixed = TRUE)
  expect_match(p$item, "plan_cells", fixed = TRUE)
  # the tflspec form and plain counts: nothing
  o$content <- list(tfl_item("plan_cells", list(categorical = "{n} ({p:.1f%})")))
  expect_identical(nrow(.check_static_rows(o, "T1")), 0L)
})

test_that("a figure: an argument off with its layer added; a time axis with no unit", {
  o <- list(kind = "figure", template = list(name = "tflspec_v1/f_km", args = km_survival_args(
    censor_marks = FALSE, risk_table = FALSE, x_label = "Time")),
    content = list(list(fn = "censor_mark", args = list(shape = "plus")),
                   list(fn = "tfl_risk_panel", args = list())))
  p <- .check_static_rows(o, "F1")
  expect_identical(p$level, c("error", "error", "warning"))
  expect_match(p$message[1L], "`censor_marks: false` and a `censor_mark` layer", fixed = TRUE)
  expect_match(p$message[3L], "\"Time (Months)\"", fixed = TRUE)
  o$template$args <- list(censor_marks = TRUE, x_label = "Time (Months)")
  expect_identical(nrow(.check_static_rows(o, "F1")), 0L)
  # a template by name alone
  expect_identical(nrow(.check_static_rows(list(kind = "figure", template = "km_simple"), "F2")), 0L)
  # the rule is by the definition: the KM figures of the series (a time_unit and an
  # x_label argument) have it, a figure with no time axis does not
  for (nm in c("f_km", "f_km_fn", "sample_km_fn", "sample_km_hybrid")) {
    expect_true(.check_has_time_axis(paste0("tflspec_v1/", nm)), info = nm)
  }
  for (nm in c("f_box", "f_trend", "f_forest_hr")) expect_false(.check_has_time_axis(paste0("tflspec_v1/", nm)), info = nm)
  p <- .check_static_rows(list(kind = "figure", template = list(name = "tflspec_v1/f_box", args = list(x_label = "Visit"))), "F3")
  expect_identical(nrow(p), 0L)
  p <- .check_static_rows(list(kind = "figure", template = list(name = "tflspec_v1/sample_km_fn", args = list(x_label = "Days on study"))), "F4")
  expect_identical(p$level, "warning")
})

test_that("a listing whose every column has a width: a note", {
  col <- function(v, w = NULL) tfl_item("listing_col", Filter(Negate(is.null),
                                                              list(vars = v, width = w)))
  o <- list(kind = "listing", content = list(tfl_item("rtf_listing", list(cols = list(
    col("USUBJID", 12), col("AEDECOD", 20), col("ASTDT", 12))))))
  p <- .check_static_rows(o, "L1")
  expect_identical(p$level, "note")
  o$content[[1L]]$args$cols[[3L]] <- col("ASTDT")
  expect_identical(nrow(.check_static_rows(o, "L1")), 0L)
})

test_that("plan_digits() by the values of a variable no analysis groups its rows by: an error", {
  an <- list(list(id = "BIGN", method = "categorical", variables = "TRT01A"),
             list(id = "VALUE", method = "continuous", by = c("TRT01A", "PARAMCD", "AVISIT"),
                  variables = "AVAL"))
  ro <- function(...) list(kind = "table", ard = list(analyses = an),
                           content = list(tfl_item("plan_digits", list(...))))
  p <- .check_digit_key_rows(ro(PARAM = list(`Alanine Aminotransferase (U/L)` = 1)), "T1")
  expect_identical(p$level, "error")
  expect_identical(p$item, "plan_digits(PARAM)")
  expect_match(p$message, "no analysis groups its rows by PARAM", fixed = TRUE)
  # a row key with its codes, a variable's or a kind's statistics, a column: fine
  expect_null(.check_digit_key_rows(ro(PARAMCD = list(ALT = 1, BILI = list(mean = 2, sd = 3)),
                                       AVAL = list(mean = 1, sd = 2), continuous = list(mean = 1),
                                       group1 = 0, default = 1), "T1"))
  # a code SPEC by the label: its key is the label's variable
  an[[2L]]$by <- c("TRT01A", "PARAM", "AVISIT")
  expect_null(.check_digit_key_rows(ro(PARAM = list(`Alanine Aminotransferase (U/L)` = 1)), "T1"))
  # the ARD's columns unknown (an analysis written as code): not judged
  an[[2L]] <- list(id = "X", method = "custom", code = "my_ard(data)")
  expect_null(.check_digit_key_rows(ro(PARAM = list(ALT = 1)), "T1"))
})

test_that("SR1189 (K27): a denominator a call splits by a column besides the groups: a warning", {
  res <- function(tpl, data = NULL, ...) suppressWarnings(tfl_template_resolve(c(
    list(id = "X", kind = "table", template = c(list(name = paste0("tflspec_v1/", tpl), by = "TRT01A"),
                                                list(...))),
    if (!is.null(data)) list(data = data))))
  # t_shift over the cells' own row: each cell's percent within its
  # category after baseline (tflspec#1265)
  p <- .check_den_split_rows(res("t_shift", denominator = "rec_sub"), "T1")
  expect_identical(p$level, "warning")
  expect_identical(p$item, "SHIFT$denominator")
  expect_match(p$message, "rec_sub has ANRIND", fixed = TRUE)
  expect_match(p$message, "`{id: <name>, from: rec_sub, distinct: [USUBJID, PARAMCD]}`", fixed = TRUE)
  # the cure first, then the laboratory templates that do it themselves
  expect_match(p$message, "distinct: [USUBJID, PARAMCD]}`. For a laboratory shift, t_lab_shift or t_lab_shift_grade do this themselves",
               fixed = TRUE)
  # t_shift's description of its denominator says it too, in both languages
  y <- paste(readLines(system.file("series/tflspec_v1/templates/t_shift.yml", package = "tflspec"),
                       encoding = "UTF-8"), collapse = "\n")
  expect_match(y, "laboratory shift use t_lab_shift or t_lab_shift_grade, which do it", fixed = TRUE)
  expect_match(y, "臨床検査のシフトには、これを自分で行う t_lab_shift か t_lab_shift_grade", fixed = TRUE)
  # a row made from it keeping every column: the same
  p <- .check_den_split_rows(res("t_shift", denominator = "lb_all",
                                 data = list(list(id = "lb_all", from = "rec_sub", where = "!is.na(ANRIND)"))), "T1")
  expect_identical(p$level, "warning")
  # a row of its own, one record a subject and parameter; the default (the
  # subjects' row); a summary over its own row, its calls by the groups: nothing
  expect_null(.check_den_split_rows(res("t_shift", denominator = "lb_post",
    data = list(list(id = "lb_post", from = "rec_sub", distinct = c("USUBJID", "PARAMCD")))), "T1"))
  expect_null(.check_den_split_rows(res("t_shift"), "T1"))
  expect_null(.check_den_split_rows(res("t_summary", population = "SAF", categorical = "SEX"), "T1"))
})
