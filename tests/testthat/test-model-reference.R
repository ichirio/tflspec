# SR1374 (#1464, #1462 point 1): a subgroup's model with no usable record of
# the reference arm gives no estimate (never a ratio against another arm), n as
# counted; an empty subgroup is a row of n = 0 and NE.

mr_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  set.seed(11)
  n <- 120
  adsl <- data.frame(STUDYID = "DMY-001", USUBJID = sprintf("DMY-%03d", seq_len(n)),
                     TRT01A = rep(c("Placebo", "Drug 10", "Drug 20"), n / 3), SAFFL = "Y",
                     stringsAsFactors = FALSE)
  i <- seq_len(n)
  adsl$G_NOREF <- ifelse(adsl$TRT01A != "Placebo" & i <= 60, "A", "B")
  adsl$G_NOEV <- ifelse(i <= 30, "A", "B")
  adsl$G_NOTIME <- ifelse(i > 30 & i <= 60, "A", "B")
  adsl$G_NO10 <- ifelse(adsl$TRT01A != "Drug 10" & i > 60, "A", "B")
  haz <- c(Placebo = .10, `Drug 10` = .06, `Drug 20` = .02)
  tt <- data.frame(USUBJID = adsl$USUBJID, PARAMCD = "OS", AVAL = round(rexp(n, haz[adsl$TRT01A]), 1) + .1,
                   CNSR = as.integer(runif(n) < .2), AVALU = "MONTHS", stringsAsFactors = FALSE)
  tt$CNSR[adsl$G_NOEV == "A" & adsl$TRT01A == "Placebo"] <- 1L
  tt$AVAL[adsl$G_NOTIME == "A" & adsl$TRT01A == "Placebo"] <- NA
  tt <- merge(tt, adsl[c("USUBJID", "TRT01A", "G_NOREF", "G_NOEV", "G_NOTIME", "G_NO10")])
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tt, file.path(d, "adam", "adtte.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "MR-1"))
  suppressMessages(copy_series_templates(d, "tflspec_v1/f_forest_hr"))
  list(dir = d, adsl = adsl, tte = tt)
}

# the report's HR rows as the figure reads them
mr_rows <- function(s, var, lvl = "A", comparison = NULL) {
  writeLines(c("id: F-1", "kind: figure", "label: Forest", "template:",
               "  name: tflspec_v1/f_forest_hr", "  param: OS", "  by: TRT01A", "  ref: Placebo",
               if (!is.null(comparison)) paste0("  comparison: ", comparison),
               paste0("  subgroup_vars: [", var, "]"), "  population: SAF", "  conditions:",
               sprintf("    - {subgroup: %s, subgroup_lvl: %s, where: !r %s == \"%s\"}", var, lvl, var, lvl)),
             file.path(s$dir, "spec", "outputs", "F-1.yml"))
  ard <- suppressMessages(as.data.frame(tfl_build_ard(tfl_read_study_spec(s$dir), dir = s$dir,
                                                      output_id = "F-1", save = FALSE)))
  tflspec:::.forest_hr_rows(ard, comparison)
}

mr_cox <- function(d, ref = "Placebo") {
  d <- d[!is.na(d$AVAL), ]
  d$TRT01A <- stats::relevel(factor(d$TRT01A), ref)
  m <- summary(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d))$conf.int
  stats::setNames(m[, 1], sub("^TRT01A", "", rownames(m)))
}

test_that("SR1374: the reference arm absent, with no event or with no time: NE, n as counted", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  s <- mr_study(withr::local_tempdir())
  # (all arms there: the rows are as survival's)
  r <- mr_rows(s, "G_NOREF", "B", comparison = "Drug 10")
  b <- s$tte[s$tte$G_NOREF == "B", ]
  expect_equal(r$estimate[r$level == "B"], unname(mr_cox(b)["Drug 10"]), tolerance = 1e-6)
  expect_equal(r$estimate[r$level == "ALL"], unname(mr_cox(s$tte)["Drug 10"]), tolerance = 1e-6)
  # the reference arm not in the subgroup: no ratio against another arm
  for (cmp in c("Drug 10", "Drug 20")) {
    r <- mr_rows(s, "G_NOREF", "A", comparison = cmp)
    a <- r[r$level == "A", ]
    expect_true(is.na(a$estimate)); expect_equal(a$txt, "NE")
    expect_equal(a$n_obs, sum(s$tte$G_NOREF == "A"))
    expect_equal(r$estimate[r$level == "ALL"], unname(mr_cox(s$tte)[cmp]), tolerance = 1e-6)
  }
  # the reference arm there with no event, or with only missing times
  for (v in c("G_NOEV", "G_NOTIME")) {
    r <- mr_rows(s, v, "A", comparison = "Drug 10")
    a <- r[r$level == "A", ]
    expect_equal(a$txt, "NE", info = v)
    expect_true(is.na(a$estimate), info = v)
    expect_equal(a$n_obs, if (v == "G_NOEV") 30 else 20, info = v)
  }
})

test_that("SR1374: a missing comparison arm is NE, the reference being there; an empty subgroup n = 0", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  s <- mr_study(withr::local_tempdir())
  r <- mr_rows(s, "G_NO10", "A", comparison = "Drug 10")
  expect_equal(r$txt[r$level == "A"], "NE")
  r <- mr_rows(s, "G_NO10", "A", comparison = "Drug 20")
  d <- s$tte[s$tte$G_NO10 == "A", ]
  expect_equal(r$estimate[r$level == "A"], unname(mr_cox(d)["Drug 20"]), tolerance = 1e-6)
  r <- mr_rows(s, "G_NO10", "X", comparison = "Drug 20")
  x <- r[r$level == "X", ]
  expect_equal(c(x$n_obs, x$txt), c("0", "NE"))
})

test_that("SR1374: a logistic model of a subgroup (ard_regression_checked) has no estimate without its reference", {
  skip_if_not_installed("cardx")
  helpers <- new.env(parent = globalenv())
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = helpers)
  set.seed(2)
  d <- data.frame(y = rbinom(90, 1, .4), arm = factor(rep(c("P", "A", "B"), 30), levels = c("P", "A", "B")))
  est <- function(x) x$stat[[which(x$variable_level == "A" & x$stat_name == "estimate")[1L]]]
  ok <- suppressMessages(helpers$ard_regression_checked(d, formula = y ~ arm, method = "glm",
    method.args = list(family = binomial), exponentiate = TRUE))
  g <- exp(coef(glm(y ~ arm, binomial, data = d)))[["armA"]]
  expect_equal(est(ok)[[1L]], g, tolerance = 1e-6)
  sub <- d[d$arm != "P", ]
  expect_message(no <- helpers$ard_regression_checked(sub, formula = y ~ arm, method = "glm",
    method.args = list(family = binomial), exponentiate = TRUE, .row = c(g = "x")), "reference arm P")
  expect_false("estimate" %in% no$stat_name)
  expect_equal(unname(unlist(no$stat[no$stat_name == "n_obs"])), c(0, 30, 30))
})
