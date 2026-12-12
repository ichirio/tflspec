# A statistic of a group with too few values is missing (NE, or the na
# text), never an error (statistics catalog, spec: SR0386; the same rule as
# SR1015's N 0).  The intervals and tests that need two values give cards
# an error row on a group of one or none; the ARD helpers (na_small_n(),
# run by fmt_ard() and tag_ard()) make it missing statistics.

test_that("a group of 1 or 0 values gives missing mean_ci, sd, se, cv; n >= 2 is as before", {
  skip_if_not_installed("cardx")
  env <- new.env()
  eval(parse(text = tfl_helpers_code()), envir = env)
  d <- data.frame(g = factor(c("one", "two", "two", "two"), levels = c("one", "two", "none")),
                  x = c(5, 2, 4, 6))
  ci <- cardx::ard_continuous_ci(d, by = g, variables = x)
  # (cardx records the error of a group it cannot compute)
  expect_true(any(lengths(ci$error) > 0L))
  out <- env$tag_ard(env$fmt_ard(ci, list(estimate = 1L)), "T", "CI")
  expect_false(any(lengths(out$error) > 0L))
  val <- function(g, s) env$ard_value(out, "CI", "x", s, g = g, na = "NE")
  for (s in c("estimate", "conf.low", "conf.high")) {
    expect_identical(val("one", s), "NE")
    expect_identical(val("none", s), "NE")
  }
  expect_identical(val("two", "estimate"), "4.0")
  expect_equal(as.numeric(env$ard_value(out, "CI", "x", "conf.low", g = "two", na = NA,
                                        digits = 6L)),
               stats::t.test(c(2, 4, 6))$conf.int[[1L]], tolerance = 1e-6)
  # the computed statistics (sd, se, cv, ...): missing, a count of 0 or 1
  st <- tfl_ard_statistics()
  cst <- st[st$kind == "continuous" & !is.na(st$fun), ]
  fns <- stats::setNames(lapply(cst$fun, function(f) eval(str2lang(f))), cst$statistic)
  sm <- cards::ard_summary(d, by = g, variables = x,
                           statistic = ~ fns[c("se", "cv", "var", "mean_lcl", "mean_ucl", "range")])
  sm <- env$tag_ard(sm, "T", "S")
  expect_false(any(lengths(sm$warning) > 0L & sm$stat_name %in% c("mean_lcl", "mean_ucl")))
  for (s in c("se", "cv", "var", "mean_lcl", "mean_ucl")) {
    expect_true(is.na(env$ard_value(sm, "S", "x", s, g = "one", na = NA)))
  }
  expect_true(is.na(env$ard_value(sm, "S", "x", "se", g = "none", na = NA)))
  expect_false(is.na(env$ard_value(sm, "S", "x", "se", g = "two", na = NA)))
})

test_that("only the small-n condition is made missing: another error stays", {
  skip_if_not_installed("cardx")
  env <- new.env()
  eval(parse(text = tfl_helpers_code()), envir = env)
  d <- data.frame(g = factor(rep("a", 3)), x = c(1, 1, 1))
  ci <- cardx::ard_continuous_ci(d, by = g, variables = x, method = "wilcox.test")
  out <- suppressWarnings(env$na_small_n(ci))
  expect_identical(lengths(out$error), lengths(ci$error))
  # an ARD with no error column is returned as it is
  tab <- cards::ard_tabulate(data.frame(S = c("M", "F")), variables = S)
  expect_identical(env$na_small_n(tab), tab)
})
