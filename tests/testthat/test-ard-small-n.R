# SR1167 (2-4-17): a statistic that cannot be computed for want of values
# (a mean's CI of a group of one) is missing (NE), never an error.  The
# methods catalog's `min_n` names the values a method needs in a group; the
# program calls such a method through tfl_ard_min_n().  The statistics
# catalog's `min_n` wraps a computed statistic in tfl_min_n().

sn_env <- function() {
  env <- new.env()
  eval(parse(text = tfl_helpers_code()), envir = env)
  env
}

test_that("SR1167: the catalogs say how many values a method or statistic needs", {
  m <- tfl_ard_methods()
  mn <- stats::setNames(m$min_n, m$method)
  expect_identical(mn[["mean_ci"]], "2")
  expect_identical(mn[["onesample_ttest"]], "2")
  expect_identical(mn[["continuous"]], "")
  expect_identical(mn[["wilcox"]], "")
  s <- tfl_ard_statistics()
  expect_true(all(c("se", "cv", "var", "mean_lcl", "mean_ucl", "geo_lcl", "geo_ucl") %in%
                    s$statistic[!is.na(s$min_n) & s$min_n == "2"]))
  expect_true(is.na(s$min_n[s$statistic == "median" & s$kind == "continuous"]))
  # a min_n that is not a whole number of values stops the reader
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  bad <- m[m$method == "mean_ci", ]
  bad$min_n <- "two"
  expect_error(tfl_write_ard_methods(bad, f), "min_n")
})

test_that("SR1167: a group of 0 or 1 values gives NE, n >= 2 is as before", {
  skip_if_not_installed("cardx")
  env <- sn_env()
  d <- data.frame(g = factor(c("one", "two", "two", "two"), levels = c("one", "two", "none")),
                  x = c(5, 2, 4, 6))
  ci <- d |> env$tfl_ard_min_n(cardx::ard_continuous_ci, min_n = 2L, by = g, variables = x)
  expect_false(any(lengths(ci$error) > 0L))
  out <- env$tag_ard(ci, "T", "CI")
  val <- function(g, s, ...) env$ard_value(out, "CI", "x", s, g = g, na = "NE", ...)
  for (s in c("estimate", "conf.low", "conf.high", "p.value")) {
    expect_identical(val("one", s), "NE")
    expect_identical(val("none", s), "NE")
  }
  # n >= 2: the method's own rows
  plain <- cardx::ard_continuous_ci(droplevels(d[d$g == "two", ]), by = g, variables = x)
  two <- ci[vapply(ci$group1_level, as.character, "") == "two", ]
  expect_identical(two$stat_name, plain$stat_name)
  expect_identical(two$stat, plain$stat)
  expect_equal(as.numeric(val("two", "conf.low", digits = 6L)),
               stats::t.test(c(2, 4, 6))$conf.int[[1L]], tolerance = 1e-6)
  # the same statistics for every group, in the levels' order
  per <- split(ci$stat_name, vapply(ci$group1_level, as.character, ""))
  expect_identical(per[["one"]], per[["two"]])
  expect_identical(unique(vapply(ci$group1_level, as.character, "")), c("one", "two", "none"))
  # the call's own statistics stay (conf.level, method, alternative); the data's are NA
  cl <- function(g, s) unlist(out$stat[vapply(out$group1_level, as.character, "") == g & out$stat_name == s])
  expect_identical(cl("one", "conf.level"), cl("two", "conf.level"))
  expect_identical(cl("none", "method"), cl("two", "method"))
  expect_identical(cl("one", "alternative"), "two.sided")
  expect_true(is.na(cl("one", "parameter")))
  # no records and a by that is not a factor: the method's own rows, no error
  d_chr <- transform(d, g = as.character(g))
  zero <- env$tfl_ard_min_n(d_chr[0L, ], cardx::ard_continuous_ci, 2L, by = g, variables = x)
  expect_s3_class(zero, "card")
  expect_identical(nrow(zero), 0L)
  expect_identical(nrow(env$tag_ard(zero, "T", "CI")), 0L)
  # no groups: all missing, or the method's own
  one <- env$tfl_ard_min_n(d[1L, ], cardx::ard_continuous_ci, 2L, variables = x)
  expect_true(all(is.na(unlist(one$stat[one$stat_name %in% c("estimate", "conf.low", "conf.high", "p.value")]))))
  expect_identical(unlist(one$stat[one$stat_name == "conf.level"]), 0.95)
  expect_false(any(lengths(one$error) > 0L))
})

test_that("SR1167: another error of the method still surfaces", {
  skip_if_not_installed("cardx")
  env <- sn_env()
  d <- data.frame(g = factor(rep("a", 4)), x = c(1, 2, 3, 4))
  expect_error(env$tfl_ard_min_n(d, cardx::ard_continuous_ci, 2L, by = g, variables = x,
                                 conf.level = 5))
  # a method with no min_n is called as it is: the program has no tfl_ard_min_n()
  sp <- function(method) {
    ac <- function(...) as.data.frame(list(...), stringsAsFactors = FALSE)
    rows <- ac(output_id = "T", analysis_id = "A", method = method, population_id = "SAF",
               by = "TRT01A", variables = "CHG")
    s <- list(
      study = ac(key = "id", value = "USUBJID"),
      datasets = ac(dataset = "ADSL", path = "adam/adsl.rds"),
      populations = ac(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
      analyses = rows)
    for (n in names(.ard_spec_sheets)) {
      for (c in .ard_spec_sheets[[n]]) if (!c %in% names(s[[n]])) s[[n]][[c]] <- NA_character_
      s[[n]] <- s[[n]][.ard_spec_sheets[[n]]]
    }
    paste(tfl_ard_program(tfl_ard_spec(s), "T"), collapse = "\n")
  }
  expect_match(sp("mean_ci"), "tfl_ard_min_n(", fixed = TRUE)
  expect_match(sp("mean_ci"), "min_n = 2L", fixed = TRUE)
  expect_no_match(sp("ttest"), "tfl_ard_min_n", fixed = TRUE)
  expect_no_match(sp("continuous"), "tfl_ard_min_n", fixed = TRUE)
})

test_that("SR1167: a computed statistic with min_n is missing for fewer values", {
  env <- sn_env()
  f <- env$tfl_min_n(function(x) stats::sd(x), 2L)
  expect_true(is.na(f(1)))
  expect_true(is.na(f(numeric(0))))
  expect_equal(f(c(1, 3)), stats::sd(c(1, 3)))
  st <- tfl_ard_statistics()
  cst <- st[st$kind == "continuous" & !is.na(st$fun), ]
  fns <- stats::setNames(lapply(seq_len(nrow(cst)), function(i) {
    g <- eval(str2lang(cst$fun[i]))
    if (!is.na(cst$min_n[i])) env$tfl_min_n(g, as.integer(cst$min_n[i])) else g
  }), cst$statistic)
  d <- data.frame(g = factor(c("one", "two", "two", "none"), levels = c("one", "two", "none")),
                  x = c(5, 2, 4, NA))
  r <- cards::ard_summary(d, by = g, variables = x,
                          statistic = ~ fns[c("se", "cv", "var", "mean_lcl", "mean_ucl", "geo_lcl",
                                              "geo_ucl", "range")])
  expect_false(any(lengths(r$warning) > 0L))
  lv <- vapply(r$group1_level, as.character, "")
  v <- function(g, s) r$stat[[which(lv == g & r$stat_name == s)]]
  for (s in c("se", "cv", "var", "mean_lcl", "mean_ucl", "geo_lcl", "geo_ucl", "range")) {
    expect_true(is.na(v("one", s)) || s == "range", info = s)
    expect_true(is.na(v("none", s)), info = s)
  }
  expect_false(is.na(v("two", "se")))
  # the setup's tfl_stats says it
  code <- tflspec:::.ard_helpers(c("se", "mean_lcl"))
  expect_match(paste(code, collapse = "\n"), "tfl_min_n(", fixed = TRUE)
})
