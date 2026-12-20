# Moved out of tests/testthat/test-tpl-denominator-values.R (attic).

test_that("ae_pt_freq and ae_max_grade take denominator, with its documentation", {
  doc <- function(nm) {
    a <- tfl_tpl_args(nm)
    a$doc[a$param == "denominator"]
  }
  for (tpl in names(dv_args)) {
    expect_true("denominator" %in% tfl_tpl_args(tpl)$param, info = tpl)
    expect_match(doc(tpl), "analysis data", fixed = TRUE, info = tpl)
    expect_match(doc(tpl), "\"data\"", fixed = TRUE, info = tpl)
  }
  expect_identical(doc("ae_pt_freq"), doc("hierarchical"))
  expect_identical(doc("ae_max_grade"), doc("hierarchical"))
})

test_that("numbers named by the values of by: the names, the numbers, the arms", {
  tpl <- "hierarchical"
  # no names, or a blank one
  expect_error(dv_expand(tpl, denominator = c(10, 8)),
               dv_msg(tpl, paste0("denominator: several numbers are named by the values of TRT01A, ",
                                  "c(\"Drug X\" = 60, \"Control\" = 55).")), fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = stats::setNames(c(10, 8), c("Drug X", ""))),
               "several numbers are named by the values of TRT01A", fixed = TRUE)
  # a name twice
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, "Drug X" = 8)),
               dv_msg(tpl, "denominator names \"Drug X\" twice."), fixed = TRUE)
  # the numbers
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, Control = 0)),
               dv_msg(tpl, paste0("denominator: the numbers are the subjects of each column: ",
                                  "positive whole numbers.")), fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, Control = 7.5)),
               "positive whole numbers", fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = "c(\"Drug X\" = 10, \"Control\" = 7.5)"),
               dv_msg(tpl, paste0("denominator \"c(\"Drug X\" = 10, \"Control\" = 7.5)\": numbers are ",
                                  "whole and each named by a value of TRT01A: ",
                                  "c(\"Drug X\" = 60, \"Control\" = 55).")), fixed = TRUE)
  # an arm missing, a name that is no arm (the code list of `by`)
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10)),
               dv_msg(tpl, paste0("denominator has no number for \"Control\", a value of TRT01A: ",
                                  "give one for each (Drug X, Control).")), fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, Control = 8, Placebo = 9)),
               dv_msg(tpl, "denominator names \"Placebo\", not a value of TRT01A (Drug X, Control)."),
               fixed = TRUE)
  # (a code list as the YAML holds it: rows of value / label)
  cl <- list(TRT01A = list(list(value = "Drug X", label = "Drug X (mg)"),
                           list(value = "Control", label = "Control")))
  expect_error(tfl_template_expand(tpl, c(list(population = "SAF", denominator = c("Drug X (mg)" = 10,
                                                                                    Control = 8)),
                                          ae_soc_args()),
                                   codelists = cl),
               "denominator names \"Drug X (mg)\", not a value of TRT01A (Drug X, Control).",
               fixed = TRUE)
  expect_silent(tfl_template_expand(tpl, c(list(population = "SAF", denominator = c("Drug X" = 10,
                                                                                     Control = 8)),
                                           ae_soc_args()),
                                    codelists = cl))
  # (no code list: the arms are the data's, which a template cannot see)
  expect_silent(tfl_template_expand(tpl, c(list(population = "SAF", denominator = c("Drug X" = 10)),
                                           ae_soc_args())))
})

# ---- header_n follows the denominator ----

dv_hdr <- function(x) {
  it <- Filter(function(i) identical(i$fn, "plan_col_header"), x$content)
  unlist(lapply(it[[1L]]$args$header, function(h) unlist(h$text)))
}
dv_why <- paste0("differs from the percentages' denominator; a header N apart from it ",
                 "is not supported yet: use header_n = \"denominator\" or \"none\".")

test_that("header_n: \"denominator\" is the denominator's N, \"none\" takes it away", {
  for (tpl in names(dv_args)) {
    for (v in list(20, c("Drug X" = 10, Control = 8), "adsl_itt", "adsl_part", "data")) {
      x <- dv_expand(tpl, denominator = v)
      expect_identical(dv_expand(tpl, denominator = v, header_n = "denominator"), x, info = tpl)
      expect_true(any(grepl("(N={n", dv_hdr(x), fixed = TRUE)), info = tpl)
      y <- dv_expand(tpl, denominator = v, header_n = "none")
      expect_false(any(grepl("N=", dv_hdr(y), fixed = TRUE)), info = tpl)
      expect_identical(y$ard, x$ard, info = tpl)
      # (the set and the tested subjects: only when they are the denominator)
      if (!identical(v, "data")) {
        expect_error(dv_expand(tpl, denominator = v, header_n = "tested"),
                     sprintf("%s: header_n = \"tested\" %s", tpl, dv_why), fixed = TRUE)
      }
      if (!identical(v, "adsl_sub")) {
        expect_error(dv_expand(tpl, denominator = v, header_n = "set"),
                     sprintf("%s: header_n = \"set\" %s", tpl, dv_why), fixed = TRUE)
      }
    }
    # the analysis set's own id is the set
    x <- dv_expand(tpl, denominator = "adsl_sub", header_n = "set")
    expect_identical(x, dv_expand(tpl), info = tpl)
    # "data" is the tested subjects
    x <- dv_expand(tpl, denominator = "data", header_n = "tested")
    expect_identical(x, dv_expand(tpl, denominator = "data"), info = tpl)
  }
  ch <- function(nm) tfl_tpl_args(nm)$doc[tfl_tpl_args(nm)$param == "header_n"]
  expect_identical(ch("ae_pt_freq"), ch("hierarchical"))
  expect_identical(ch("ae_max_grade"), ch("hierarchical"))
})
