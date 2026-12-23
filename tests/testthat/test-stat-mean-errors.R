# SR1208 (3-1-12): the series' statistics mean_lse / mean_use (mean -/+ 1 SE)
# and mean_lsd / mean_usd (mean -/+ 1 SD); NA where there is no value.

test_that("SR1208: mean +/- SE and mean +/- SD, by hand counts; NA for fewer than 2 values", {
  env <- new.env()
  eval(parse(text = tfl_helpers_code()), envir = env)
  st <- tfl_ard_statistics()
  nm <- c("mean_lse", "mean_use", "mean_lsd", "mean_usd")
  expect_true(all(nm %in% st$statistic))
  expect_true(all(st$min_n[match(nm, st$statistic)] == "2"))
  fn <- function(s) {
    g <- eval(str2lang(st$fun[st$statistic == s]))
    env$tfl_min_n(g, 2L)
  }
  # 10, 12, 14: mean 12, SD 2, SE 2 / sqrt(3) = 1.154701
  x <- c(10, 12, 14)
  expect_equal(fn("mean_lsd")(x), 10)
  expect_equal(fn("mean_usd")(x), 14)
  expect_equal(fn("mean_lse")(x), 12 - 2 / sqrt(3))
  expect_equal(fn("mean_use")(x), 12 + 2 / sqrt(3))
  expect_equal(fn("mean_use")(x), 13.154701, tolerance = 1e-6)
  # one value, none: missing (no SD, no SE)
  for (s in nm) {
    expect_true(is.na(fn(s)(5)), info = s)
    expect_true(is.na(fn(s)(numeric(0))), info = s)
  }
  # the note says what the statistic is not
  expect_match(st$note[st$statistic == "mean_lse"], "not a confidence interval", fixed = TRUE)
})

test_that("SR1208: f_trend draws the limits mean_lse / mean_use from the ARD; its default stays the CI", {
  rep <- function(...) {
    f <- tempfile(fileext = ".yml")
    on.exit(unlink(f))
    writeLines(c("id: F-1", "kind: figure", "label: Vital signs", "template:", "  name: tflspec_v1/f_trend",
                 "  population: SAF", "  from: ADVS", "  param: SYSBP", "  by: TRT01A", "  value: CHG", ...), f)
    paste(tfl_content_code(tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))),
          collapse = "\n")
  }
  default <- rep()
  expect_match(default, "\"mean_lcl\", \"mean_ucl\"", fixed = TRUE)
  expect_false(grepl("mean_lse|mean_use", default))
  se <- rep("  lower: mean_lse", "  upper: mean_use")
  expect_match(se, "stats = c(\"N\", \"mean\", \"mean_lse\", \"mean_use\")", fixed = TRUE)
  expect_match(se, "geom_errorbar", fixed = TRUE)
})
