# Moved out of tests/testthat/test-tpl-fig-e2e-fixes.R (attic).

# the forms of km the removed km_survival and km_cumulative were
km_forms <- list(km = list(), survival = km_survival_args(), cumulative = km_cumulative_args())

test_that("km: several parameters in the data and no `param` is stopped, naming them", {
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("dplyr")
  all_p <- tflspec::adtte
  expect_gt(length(unique(all_p$PARAMCD)), 1L)
  for (tpl in names(km_forms)) {
    e <- tryCatch(do.call(tfl_tpl, c(list(all_p, "km", by = "TRT01A"), km_forms[[tpl]])),
                  error = function(e) conditionMessage(e))
    expect_match(e, "more than one PARAMCD", info = tpl)
    for (pc in unique(all_p$PARAMCD)) expect_match(e, pc, fixed = TRUE, info = tpl)
  }
  expect_match(tryCatch(tfl_tpl(all_p, "km", by = "TRT01A"), error = conditionMessage), "give `param`",
               fixed = TRUE)
  # one parameter (or a dataset with no PARAMCD): drawn
  expect_s3_class(do.call(tfl_tpl, c(list(e2e_pfs(), "km", by = "TRT01A"), km_survival_args())), "ggsurvfit")
  one <- e2e_pfs()
  one$PARAMCD <- NULL
  expect_s3_class(tfl_tpl(one, "km", by = "TRT01A"), "ggsurvfit")
})

test_that("km family: subjects with no AVAL or no CNSR are left out, with a warning and their count", {
  skip_if_not_installed("ggsurvfit")
  df <- e2e_pfs()
  df$CNSR[2L] <- NA
  df$AVAL[3L] <- NA
  df$AVAL[4L] <- NA
  df$CNSR[4L] <- NA
  for (tpl in names(km_forms)) {
    expect_warning(p <- do.call(tfl_tpl, c(list(df, "km", by = "TRT01A"), km_forms[[tpl]])),
                   "km: 3 subjects with a missing AVAL or CNSR were left out", fixed = TRUE)
    expect_s3_class(p, "ggsurvfit")
  }
  # the same curves as the data without them
  ok <- df[!is.na(df$AVAL) & !is.na(df$CNSR), ]
  p1 <- suppressWarnings(tfl_tpl(df, "km", by = "TRT01A", y_type = "survival", median_line = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside"))
  p2 <- tfl_tpl(ok, "km", by = "TRT01A", y_type = "survival", median_line = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside")
  expect_identical(tplfig_png(p1), tplfig_png(p2))
  # clean data: no word
  expect_no_warning(tfl_tpl(ok, "km", by = "TRT01A", y_type = "survival", median_line = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside"))
  # the time and censor variables the report names
  df2 <- ok
  df2$MYT <- df2$AVAL
  df2$MYT[1L] <- NA
  expect_warning(tfl_tpl(df2, "km", by = "TRT01A", time = "MYT"), "missing MYT or CNSR", fixed = TRUE)
})

test_that("km: the median in the legend is rounded as the tables are (half away from zero in a SAS study)", {
  skip_if_not_installed("ggsurvfit")
  # one arm of three subjects, the median at 7.85
  df <- data.frame(USUBJID = c("A", "B", "C"), TRT01A = "Arm", AVAL = c(5, 7.85, 9), CNSR = 0L,
                   AVALU = "MONTHS", PARAMCD = "X", stringsAsFactors = FALSE)
  label <- function(rounding) {
    old <- options(rtfreporter.rounding = rounding)
    on.exit(options(old))
    p <- tfl_tpl(df, "km", by = "TRT01A", legend_median = TRUE)
    unname(p$scales$get_scales("colour")$labels)
  }
  expect_match(label("sas"), "^All: 7\\.9 ")
  expect_match(label("r"), "^All: 7\\.8 ")
  # the digits
  old <- options(rtfreporter.rounding = "sas")
  on.exit(options(old))
  p <- tfl_tpl(df, "km", by = "TRT01A", legend_median = TRUE, legend_median_digits = 2)
  expect_match(unname(p$scales$get_scales("colour")$labels), "^All: 7\\.85 ")
  # a median that is not reached
  df$CNSR <- 1L
  p <- tfl_tpl(df, "km", by = "TRT01A", legend_median = TRUE)
  expect_match(unname(p$scales$get_scales("colour")$labels), "^All: NE ")
})

test_that("km family: the x axis reaches the last time (the next break), whatever the step", {
  skip_if_not_installed("ggsurvfit")
  df <- e2e_pfs()
  # (the last time in months; a time in days is converted at 365.25 / 12)
  last <- max(df$AVAL / ifelse(df$AVALU == "DAYS", 365.25 / 12, 1))
  for (tpl in names(km_forms)) {
    for (step in c(1, 3, 7)) {
      p <- do.call(tfl_tpl, c(list(df, "km", by = "TRT01A", x_step = step), km_forms[[tpl]]))
      lim <- p$scales$get_scales("x")$limits
      expect_gte(max(lim), last - 1e-6, label = sprintf("%s, step %s", tpl, step))
      expect_lt(max(lim), last + step + 1e-6, label = sprintf("%s, step %s", tpl, step))
      expect_identical(max(lim) %% step, 0, label = sprintf("%s, step %s", tpl, step))
    }
  }
  # an x_max the report names stays
  p <- tfl_tpl(df, "km", by = "TRT01A", x_step = 3, x_max = 12, y_type = "survival", median_line = TRUE, ci = "none", pvalue = TRUE, censor_marks = TRUE, legend = "inside")
  expect_identical(max(p$scales$get_scales("x")$limits), 12)
  # the code
  km <- function(...) {
    k <- tfl_template_expand("km", km_survival_args(by = "TRT01A", ...))
    unlist(lapply(k$data$steps, function(s) if (identical(s$step, "code")) s$code))
  }
  expect_true("x_breaks <- seq(0, ceiling(max(fit$time) / 3 - 1e-8) * 3, by = 3)" %in% km(x_step = 3))
})

test_that("mean_ci: a group with one record at a visit has no bar and no warning", {
  skip_if_not_installed("dplyr")
  # the first visits only (the later ones have a record or two a group)
  df <- e2e_mean_df()
  df <- df[df$AVISITN <= 6, ]
  arm <- sort(unique(df$TRT01A))[1L]
  at <- df$TRT01A == arm & df$AVISITN == max(df$AVISITN)
  df <- df[!at | cumsum(at) == 1L, ]
  expect_equal(sum(df$TRT01A == arm & df$AVISITN == max(df$AVISITN)), 1L)
  expect_no_warning(p <- tpl_mean_ci(e2e_visits(df), group = TRT01A, param = "SYSBP"))
  eb <- ggplot2::layer_data(p, 3L)
  expect_identical(sum(is.na(eb$ymin)), 1L)
  expect_identical(sum(is.na(eb$ymax)), 1L)
  expect_false(anyNA(ggplot2::layer_data(p, 2L)$y))
  # the others are mean -/+ t * se
  d <- df[df$TRT01A != arm & df$AVISITN == max(df$AVISITN), ]
  g <- d[d$TRT01A == d$TRT01A[1L], "AVAL"]
  expect_equal(max(eb$ymax, na.rm = TRUE) >= mean(g), TRUE)
  # the code
  k <- tfl_template_expand("mean_ci", list(param = "SYSBP", data = "ADVS", group = "TRT01A"))
  code <- paste(tflspec:::.fig_stats_code(k$data$steps[length(k$data$steps)], "df")$code, collapse = "\n")
  expect_match(code, "ifelse(n > 1, mean - qt(0.975, pmax(n - 1, 1)) * se, NA_real_)", fixed = TRUE)
})

test_that("mean_se / mean_ci: a record with no value is left out, with a warning and its count", {
  skip_if_not_installed("dplyr")
  df <- e2e_mean_df()
  expect_false(anyNA(df$AVAL))
  df$TRT01A <- as.character(df$TRT01A)
  df$AVAL[c(2L, 3L)] <- NA
  # (a missing group and no value at once: counted once, as the group's)
  df$TRT01A[4L] <- NA
  df$AVAL[4L] <- NA
  for (nm in c("mean_se", "mean_ci")) {
    f <- get(paste0("tpl_", nm))
    w <- character()
    p <- withCallingHandlers(f(e2e_visits(df), group = TRT01A, param = "SYSBP"),
                             warning = function(x) {
                               w <<- c(w, conditionMessage(x))
                               invokeRestart("muffleWarning")
                             })
    expect_identical(w, c(sprintf("%s: 1 records with an empty TRT01A or AVISIT were left out", nm),
                          sprintf("%s: 2 records with a missing AVAL were left out", nm)), info = nm)
    # the means of the records that are left
    clean <- f(e2e_visits(df[-(2:4), ]), group = TRT01A, param = "SYSBP")
    expect_identical(ggplot2::layer_data(p, 2L), ggplot2::layer_data(clean, 2L), info = nm)
    expect_no_warning(f(e2e_visits(df[-(2:4), ]), group = TRT01A, param = "SYSBP"))
  }
  # the variable averaged is the one named
  chg <- e2e_mean_df()
  chg$CHG[5L] <- NA
  expect_warning(tpl_mean_se(e2e_visits(chg), group = TRT01A, value = CHG, param = "SYSBP"),
                 sprintf("mean_se: %d records with a missing CHG were left out", sum(is.na(chg$CHG))),
                 fixed = TRUE)
})

test_that("mean_se in a study: records with no value reach the summary, which says them", {
  skip_on_cran()
  skip_if_not_installed("haven")
  vs <- tflspec::advs
  k <- which(vs$PARAMCD == "SYSBP")[c(3L, 9L, 20L)]
  vs$AVAL[k] <- NA
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  e2e_study(d, list(adsl = tflspec::adsl, advs = vs), "F-1", "mean_se",
            list(param = "SYSBP", population = "SAF", data = "ADVS", group = "TRT01A"))
  # the data step no longer drops them unseen
  x <- tfl_template_expand("mean_se", list(param = "SYSBP", data = "ADVS", group = "TRT01A"))
  exprs <- unlist(lapply(x$data$steps, function(s) if (identical(s$step, "filter")) s$expr))
  expect_true("!is.na(AVISITN)" %in% exprs)
  expect_false(any(grepl("!is.na(AVAL) & !is.na(AVISITN)", exprs, fixed = TRUE)))
  w <- character()
  withCallingHandlers(suppressMessages(tfl_run_output("F-1", dir = d)),
                      warning = function(x) {
                        w <<- c(w, conditionMessage(x))
                        invokeRestart("muffleWarning")
                      })
  saf <- tflspec::adsl$USUBJID[tflspec::adsl$SAFFL == "Y"]
  n <- sum(is.na(vs$AVAL[k]) & vs$USUBJID[k] %in% saf)
  expect_gt(n, 0L)
  expect_true(any(grepl(sprintf("mean_se: %d records with a missing AVAL were left out", n), w, fixed = TRUE)))
})

test_that("waterfall: one bar a subject by default, each subject's smallest value, said", {
  skip_if_not_installed("dplyr")
  d <- data.frame(USUBJID = c("A", "A", "B", "B", "B", "C"),
                  AVISIT = c("W6", "W12", "W6", "W12", "W18", "W6"),
                  PCHG = c(-10, -10, 5, -20, -3, 30), stringsAsFactors = FALSE)
  expect_warning(p <- tpl_waterfall(d, value = PCHG),
                 "waterfall: one bar a subject, the smallest PCHG of each (the first of a tie): 3 of 6 records left out",
                 fixed = TRUE)
  b <- ggplot2::layer_data(p, 1L)
  expect_identical(nrow(b), 3L)
  # the largest first: C 30, A -10, B -20 (a bar's value as ymin + ymax: ggplot2
  # before 4.0 puts a negative bar's y at 0)
  expect_identical(b$ymin + b$ymax, c(30, -10, -20))
  # a tie: the first record in the data
  kept <- p$layers[[1L]]$data
  expect_identical(kept$AVISIT[kept$USUBJID == "A"], "W6")
  # one record a subject: nothing said, nothing changed
  one <- d[c(1L, 4L, 6L), ]
  expect_no_warning(q <- tpl_waterfall(one, value = PCHG))
  bq <- ggplot2::layer_data(q, 1L)
  expect_identical(bq$ymin + bq$ymax, c(30, -10, -20))
  # a subject with no value is not a bar (its record is no record)
  expect_identical(nrow(ggplot2::layer_data(suppressWarnings(tpl_waterfall(rbind(d, d[1L, ]), value = PCHG)), 1L)), 3L)
})

test_that("waterfall in a study: `where` is the report's own reduction; several records a subject are said", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dat <- list(adsl = tflspec::adsl, adtr = tflspec::adtr)
  e2e_study(d, dat, "F-1", "waterfall", list(param = "SUMDIAM", population = "SAF"))
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "F-1.yml")), st)
  w <- character()
  p <- withCallingHandlers(tfl_content_run(ro, tflspec:::.contents_fig_data(ro, st, d), study = st),
                           warning = function(x) {
                             w <<- c(w, conditionMessage(x))
                             invokeRestart("muffleWarning")
                           })
  saf <- tflspec::adsl$USUBJID[tflspec::adsl$SAFFL == "Y"]
  r <- tflspec::adtr[tflspec::adtr$PARAMCD == "SUMDIAM" & tflspec::adtr$USUBJID %in% saf & !is.na(tflspec::adtr$PCHG), ]
  expect_identical(nrow(ggplot2::layer_data(p, 1L)), length(unique(r$USUBJID)))
  expect_true(any(grepl("one bar a subject", w, fixed = TRUE)))
  # `where` that leaves several records a subject: said, one bar a record
  x <- tfl_template_expand("waterfall", list(param = "SUMDIAM", where = "PCHG < 1000"))
  codes <- unlist(lapply(x$data$steps, function(s) if (identical(s$step, "code")) s$code))
  expect_true(any(grepl("have more than one record, a bar for each", codes, fixed = TRUE)))
  expect_false(any(grepl("one bar a subject, the smallest", codes, fixed = TRUE)))
})

test_that("waterfall by response: a subject with no response is a grey bar with a key, Missing", {
  skip_if_not_installed("dplyr")
  df <- tflspec::adtr[tflspec::adtr$AVISIT == "WEEK 12" & !is.na(tflspec::adtr$PCHG), ]
  df <- df[!duplicated(df$USUBJID), ]
  bor <- tflspec::adrs[tflspec::adrs$PARAMCD == "BOR", c("USUBJID", "AVALC")]
  names(bor)[2L] <- "BOR"
  m <- merge(df, bor, by = "USUBJID", all.x = TRUE)
  expect_false(anyNA(m$BOR))
  fill_scale <- function(p) ggplot2::ggplot_build(p)$plot$scales$get_scales("fill")
  p0 <- tpl_waterfall(m, by_response = TRUE)
  expect_false("Missing" %in% fill_scale(p0)$get_limits())
  m$BOR[2L] <- NA
  m$BOR[3L] <- NA
  p <- tpl_waterfall(m, by_response = TRUE)
  expect_true("Missing" %in% fill_scale(p)$get_limits())
  expect_identical(sum(ggplot2::layer_data(p, 1L)$fill == "grey80"), 2L)
  # the other bars: the response colours, as before
  expect_identical(sort(setdiff(unique(ggplot2::layer_data(p, 1L)$fill), "grey80")),
                   sort(setdiff(unique(ggplot2::layer_data(p0, 1L)$fill), "grey80")))
  # the report's own colours over it
  q <- tpl_waterfall(m, by_response = TRUE, plot = list(colours = list(Missing = "black")))
  expect_identical(sum(ggplot2::layer_data(q, 1L)$fill == "black"), 2L)
})

test_that("waterfall: a bar beyond the axis is cut off with a warning and its count", {
  skip_if_not_installed("dplyr")
  df <- tflspec::adtr[tflspec::adtr$AVISIT == "WEEK 12" & !is.na(tflspec::adtr$PCHG), ]
  df <- df[!duplicated(df$USUBJID), ]
  # (the package's data has a bar beyond the axis: cut here)
  df$PCHG <- pmin(df$PCHG, 100)
  expect_no_warning(tpl_waterfall(df))
  df$PCHG[1:2] <- c(140, 250)
  expect_warning(tpl_waterfall(df), "waterfall: 2 bars beyond the axis (-100 to 100) are cut off", fixed = TRUE)
})
