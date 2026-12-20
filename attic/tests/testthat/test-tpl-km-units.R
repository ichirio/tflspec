# Moved out of tests/testthat/test-tpl-km-units.R (attic).

# The KM templates on real ADaM: AVAL's unit from AVALU, the subjects with an
# empty group, the p-value clear of the legend

# tflspec's adtte (ggsurvfit's, attached by an earlier test, has no TRT01A)
adtte <- tflspec::adtte

test_that("km as the survival on tflspec::adtte OS (AVAL in months): an axis of 0 to 24 months", {
  skip_if_not_installed("ggsurvfit")
  df <- adtte[adtte$PARAMCD == "OS", ]
  expect_true(all(df$AVALU == "MONTHS"))
  p <- suppressWarnings(tfl_tpl(df, "km", by = TRT01A, y_type = "survival", median_line = TRUE, risk_table = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside"))
  b <- ggplot2::ggplot_build(p)
  tm <- unlist(lapply(b$data, function(x) x$x))
  expect_gt(max(tm), 20)
  expect_lte(max(tm), 24)
  # the medians are the data's own, in months
  keep <- !is.na(df$TRT01A)
  fit <- survival::survfit(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = df[keep, ])
  want <- unname(summary(fit)$table[, "median"])
  pd <- p$data
  got <- vapply(split(pd, as.character(pd$strata))[c("Drug X", "Control")], function(x) {
    min(x$time[x$estimate <= 0.5])
  }, 1)
  expect_equal(unname(got), want, tolerance = 1e-8)
  expect_true(all(want > 1 & want < 24))
  expect_identical(p$labels$x, "Time (Months)")
})

test_that("the subjects with an empty group: left out, with a warning, in the program too", {
  skip_if_not_installed("ggsurvfit")
  df <- adtte[adtte$PARAMCD == "OS", ]
  df$TRT01A <- as.character(df$TRT01A)
  expect_identical(sum(is.na(df$TRT01A)), 2L)
  # (a blank is NA in study$adam)
  df$TRT01A[which(!is.na(df$TRT01A))[1L]] <- NA
  for (form in list(km_survival_args(), km_cumulative_args())) {
    expect_warning(p <- do.call(tfl_tpl, c(list(df, "km", by = "TRT01A"), form)),
                   "km: 3 subjects with an empty TRT01A were left out", fixed = TRUE)
    # only the named groups: the curves (and so the rows at risk)
    expect_setequal(unique(as.character(p$data$strata)), c("Drug X", "Control"))
  }
  # none empty: no warning
  ok <- df[!is.na(df$TRT01A), ]
  expect_no_warning(tfl_tpl(ok, "km", by = TRT01A, y_type = "survival", median_line = TRUE, risk_table = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside"))
  # the program (B): the filter with its comment, and the warning
  x <- tfl_template_expand("km", km_survival_args(by = "TRT01A"))
  code <- paste(.fig_steps_code(x$data$steps)$code, collapse = "\n")
  expect_match(code, "# the subjects with an empty TRT01A have no curve: left out, with a warning",
               fixed = TRUE)
  expect_match(code, "filter(!is.na(TRT01A))", fixed = TRUE)
  expect_match(code, paste0("warning(\"km: \", n_before - nrow(df), ",
                            "\" subjects with an empty TRT01A were left out\", call. = FALSE)"),
               fixed = TRUE)
})

test_that("the p-value: in a corner the curves and the legend leave free", {
  pv <- function(form, ...) {
    x <- tfl_template_expand("km", form(by = "TRT01A", ...))
    it <- Filter(function(it) identical(it$args$fn, "add_pvalue"), x$content)[[1L]]
    it$args$args
  }
  # survival: the bottom left (the legend inside at the top right)
  expect_identical(pv(km_survival_args),
                   list(location = "annotation", x = 0, y = 0.05, hjust = 0, vjust = 0))
  # ... the top right (ggsurvfit's) when the legend is at the bottom left
  expect_identical(pv(km_survival_args, legend = "inside_bl"), list(location = "annotation"))
  expect_identical(pv(km_survival_args, legend = "inside_bl", x_max = 24),
                   list(location = "annotation", x = 24, hjust = 1))
  # cumulative: the bottom right (ggsurvfit's), at an axis's end; the top
  # left when the legend is at the bottom right
  expect_identical(pv(km_cumulative_args), list(location = "annotation"))
  expect_identical(pv(km_cumulative_args, x_max = 52), list(location = "annotation", x = 52, hjust = 1))
  expect_identical(pv(km_cumulative_args, legend = "inside_br"),
                   list(location = "annotation", x = 0, y = 0.95, hjust = 0, vjust = 1))
  # a caption: no place
  expect_identical(pv(km_survival_args, pvalue_location = "caption"), list(location = "caption"))
})
