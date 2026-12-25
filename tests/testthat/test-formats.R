# tfl_formats(): one formats map, checked once, as the ARD or plan_digits()
# takes it; a parameter's own formats (by PARAMCD) and significant digits
# (4s) on the ARD's route (canon 2026-11-18).  cards' sample data only.

test_that("tfl_formats(): the ARD's text and plan_digits()' arguments (SR1185, SR1186)", {
  f <- list(N = 0, mean = 1, sd = 2L, "AGE:sd" = 3, AUCLST = list(mean = 2, sd = "4s"))
  # the sheet's text: a nested key PARAMCD:<value>:<stat>, a flat key
  # <variable>:<stat> (SR1188)
  expect_identical(tfl_formats(f),
                   "N=0 | mean=1 | sd=2 | AGE:sd=3 | PARAMCD:AUCLST:mean=2 | PARAMCD:AUCLST:sd=4s")
  expect_identical(tfl_formats(NULL), NA_character_)
  expect_identical(tfl_formats(list()), NA_character_)
  # (the sheet's empty cell)
  expect_identical(tfl_formats(NA_character_), NA_character_)
  expect_identical(tfl_formats(""), NA_character_)
  pd <- tfl_formats(f, "plan_digits", by = c("TRT01A", "PARAMCD"))
  expect_identical(pd$continuous, list(N = 0L, mean = 1L, sd = 2L))
  expect_identical(pd$AGE, list(sd = 3L))
  expect_identical(pd$PARAMCD, list(AUCLST = list(mean = 2L, sd = "4s")))
  pd <- tfl_formats(f, "plan_digits", by = "TRT01A")
  expect_identical(pd$AGE, list(sd = 3L))
  expect_identical(pd$AUCLST, list(mean = 2L, sd = "4s"))
  expect_null(pd$PARAMCD)
  # the text the analyses sheet holds, read back
  expect_identical(tfl_formats("mean=1 | ALB:sd=4s"), "mean=1 | ALB:sd=4s")
  expect_identical(tfl_formats(list("mean=1", "PARAMCD:ALB:sd=4s")), "mean=1 | PARAMCD:ALB:sd=4s")
  # the same form both ways: the text read back gives the map's own text
  expect_identical(tfl_formats(tfl_formats(f)), tfl_formats(f))
})

test_that("tfl_formats() stops what a route cannot say", {
  expect_error(tfl_formats(list(mean = "4x")), "mean: a format is")
  expect_error(tfl_formats(list(mean = 1.5)), "whole number")
  expect_error(tfl_formats(list(1, 2)), "is a map")
  expect_error(tfl_formats(list(ALB = list(1))), "ALB: is a map")
  expect_error(tfl_formats(list(p = "xx.x%"), "plan_digits"), "p: plan_digits\\(\\) takes")
  expect_identical(tfl_formats(list(p = "xx.x%", p.value = "pvalue")), "p=xx.x% | p.value=pvalue")
  expect_error(tfl_formats(list(mean = "0s")), "mean: a format is")
})

test_that("4s is fmt_signif() in the ARD program; the ARD check takes it", {
  expect_identical(tflspec:::.fmt_r("4s"), "function(x) dplyr::na_if(rtfreporter::fmt_signif(x, 4L), \"\")")
  expect_identical(tflspec:::.fmt_r("12s"), "function(x) dplyr::na_if(rtfreporter::fmt_signif(x, 12L), \"\")")
  # a missing value stays missing, as with cards' own formats
  f <- eval(parse(text = tflspec:::.fmt_r("4s")))
  expect_identical(f(c(12.3456, NA)), c("12.35", NA))
  expect_true(all(tflspec:::.fmt_ok(c("4s", "1s", "xx.x", "2", "pvalue"))))
  expect_false(any(tflspec:::.fmt_ok(c("0s", "s", "4.5s"))))
})

# A spec of one by_visit-like analysis of cards' ADLB: AVAL by the arm, the
# parameter and the visit, with `formats`
fmt_lb_spec <- function(formats, by = "TRTA | PARAMCD | AVISIT", variables = "AVAL", post = NA,
                        study = list()) {
  S <- .ard_spec_sheets
  tfl_ard_spec(list(
    study = exact_sheet(c(list(list(key = "id", value = "USUBJID")), study), S$study),
    datasets = exact_sheet(list(list(dataset = "ADSL", path = "adam/ADSL.rds"),
                                list(dataset = "ADLB", path = "adam/ADLB.rds")), S$datasets),
    populations = exact_sheet(list(list(population_id = "SAF", dataset = "ADSL",
                                        where = "SAFFL == \"Y\"")), S$populations),
    analyses = exact_sheet(list(list(
      output_id = "T", analysis_id = "LB", population_id = "SAF", dataset = "ADLB",
      method = "continuous", by = by, variables = variables,
      statistics = "N | mean | sd | median | min | max", formats = formats, post = post)),
      S$analyses)))
}

fmt_lb_pick <- function(a, param, stat) {
  a <- as.data.frame(a)
  lv <- function(v) vapply(v, function(z) if (length(z)) as.character(z[[1L]]) else NA_character_, "")
  k <- which(lv(a$group2_level) == param & a$stat_name == stat)
  list(stat = unlist(a$stat[k]), fmt = unlist(a$stat_fmt[k]))
}

test_that("a parameter's own formats (PARAMCD in by): its rows only, after the format step", {
  # (a study without `rounding:` writes round-to-even into its program, SR0357: label_round() must do the same here)
  withr::local_options(cards.round_type = "round-to-even")
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  params <- sort(unique(as.character(adam$ADLB$PARAMCD)))
  p1 <- params[1L]
  sp <- fmt_lb_spec(sprintf("mean=1 | sd=2 | PARAMCD:%s:mean=3 | PARAMCD:%s:sd=4s", p1, p1))
  code <- paste(tfl_ard_code(sp, save = FALSE), collapse = "\n")
  expect_match(code, sprintf(paste0("update_ard_fmt_fun(stat_names = \"mean\", fmt_fun = 3L, ",
                                    "filter = sapply(group2_level, as.character) %%in%% \"%s\")"), p1), fixed = TRUE)
  expect_match(code, sprintf(paste0("update_ard_fmt_fun(stat_names = \"sd\", fmt_fun = ",
                                    "function(x) na_if(rtfreporter::fmt_signif(x, 4L), \"\"), ",
                                    "filter = sapply(group2_level, as.character) %%in%% \"%s\")"), p1), fixed = TRUE)
  expect_match(code, "apply_fmt_fun(replace = TRUE)", fixed = TRUE)
  expect_silent(parse(text = code))
  # (the parameter's own is not a variable's: the call's fmt_fun has none)
  expect_false(grepl(paste0(p1, " ~"), code, fixed = TRUE))
  a <- suppressMessages(suppressWarnings(tfl_build_ard(sp, dir = dir, save = FALSE)))
  dec <- function(x, d) cards::label_round(d)(x)
  m <- fmt_lb_pick(a, p1, "mean")
  expect_gt(length(m$fmt), 0L)
  expect_identical(m$fmt, vapply(m$stat, dec, "", d = 3L))
  s <- fmt_lb_pick(a, p1, "sd")
  # (a missing sd has no text)
  expect_identical(s$fmt, dplyr::na_if(rtfreporter::fmt_signif(unlist(s$stat), 4L), ""))
  # every other parameter: the statistics' formats
  for (p in params[-1L]) {
    m <- fmt_lb_pick(a, p, "mean")
    expect_identical(m$fmt, vapply(m$stat, dec, "", d = 1L))
    s <- fmt_lb_pick(a, p, "sd")
    expect_identical(s$fmt, vapply(s$stat, dec, "", d = 2L))
  }
})

test_that("a flat key, and a nested one without PARAMCD in by, stay a variable's own (SR1186)", {
  skip_if_not_installed("cards")
  # without PARAMCD in by: the nested key is the variable's
  code <- paste(tfl_ard_code(fmt_lb_spec("mean=1 | PARAMCD:AVAL:sd=3", by = "TRTA | AVISIT"),
                             save = FALSE), collapse = "\n")
  expect_false(grepl("update_ard_fmt_fun(stat_names", code, fixed = TRUE))
  expect_match(code, "sd = 3L", fixed = TRUE)
  # PARAMCD in by, a flat key: the variable's, never a parameter's
  code <- paste(tfl_ard_code(fmt_lb_spec("mean=1 | AVAL:sd=3 | ALB:mean=3"), save = FALSE),
                collapse = "\n")
  expect_false(grepl("update_ard_fmt_fun(stat_names", code, fixed = TRUE))
})

test_that("4s on the ARD's route: the statistic's stat_fmt is fmt_signif()'s", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  sp <- fmt_lb_spec("mean=3s | sd=2", by = "TRTA | PARAMCD")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  a <- suppressMessages(suppressWarnings(tfl_build_ard(sp, dir = dir, save = FALSE)))
  for (p in unique(as.character(adam$ADLB$PARAMCD))[1:2]) {
    m <- fmt_lb_pick(a, p, "mean")
    expect_identical(m$fmt, rtfreporter::fmt_signif(unlist(m$stat), 3L))
  }
})

test_that("4s rounds by the study's rounding in a program of its own", {
  rnd <- list(list(key = "rounding", value = "sas"))
  code <- function(f) paste(tfl_ard_code(fmt_lb_spec(f, study = rnd), save = FALSE), collapse = "\n")
  expect_match(code("mean=3s"), "options(rtfreporter.rounding = \"sas\", cards.round_type = \"round-half-up\")",
               fixed = TRUE)
  expect_match(code("mean=3"), "options(cards.round_type = \"round-half-up\")", fixed = TRUE)
})

test_that("a parameter's own formats with a code list of PARAMCD (its levels a factor, SR1186)", {
  # (as above: SR0357, round-to-even)
  withr::local_options(cards.round_type = "round-to-even")
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  params <- rev(sort(unique(as.character(adam$ADLB$PARAMCD))))
  p1 <- params[2L]
  sp <- fmt_lb_spec(sprintf("mean=1 | PARAMCD:%s:mean=3", p1), by = "TRTA | PARAMCD")
  cl <- list(codelists = data.frame(output_id = "T", variable = "PARAMCD", value = params,
                                    label = NA_character_, order = seq_along(params)))
  a <- suppressMessages(suppressWarnings(tfl_build_ard(sp, dir = dir, save = FALSE, codelists = cl)))
  expect_true(is.factor(a$group2_level[[1L]]))
  for (p in params[1:2]) {
    m <- fmt_lb_pick(a, p, "mean")
    expect_identical(m$fmt, vapply(m$stat, cards::label_round(if (p == p1) 3L else 1L), ""), info = p)
  }
})

test_that("inside a stack a nested key is a variable's own; with PARAMCD in by it stops (SR1186)", {
  S <- .ard_spec_sheets
  stack <- function(by, formats) {
    sp <- fmt_lb_spec(NA)
    sp$analyses <- exact_sheet(list(
      list(output_id = "T", analysis_id = "ST", population_id = "SAF", dataset = "ADLB",
           method = "cards::ard_stack", by = by),
      list(output_id = "T", analysis_id = "LB", parent = "ST", method = "continuous",
           variables = "AVAL", statistics = "mean | sd", formats = formats)), S$analyses)
    paste(tfl_ard_code(tfl_ard_spec(unclass(sp)), save = FALSE), collapse = "\n")
  }
  expect_identical(stack("TRTA", "PARAMCD:AVAL:sd=3"), stack("TRTA", "AVAL:sd=3"))
  expect_error(stack("TRTA | PARAMCD", "PARAMCD:ALB:sd=3"), "T / LB: formats: a parameter's own")
})
