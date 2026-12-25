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
  adsl$G_NO10 <- ifelse(adsl$TRT01A != "Drug 10" & i > 60, "A", "B")
  haz <- c(Placebo = .10, `Drug 10` = .06, `Drug 20` = .02)
  tt <- data.frame(USUBJID = adsl$USUBJID, PARAMCD = "OS", AVAL = round(rexp(n, haz[adsl$TRT01A]), 1) + .1,
                   CNSR = as.integer(runif(n) < .2), AVALU = "MONTHS", stringsAsFactors = FALSE)
  tt$CNSR[adsl$G_NOEV == "A" & adsl$TRT01A == "Placebo"] <- 1L
  tt <- merge(tt, adsl[c("USUBJID", "TRT01A", "G_NOREF", "G_NOEV", "G_NO10")])
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tt, file.path(d, "adam", "adtte.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "MR-1"))
  suppressMessages(copy_series_templates(d, "tflspec_v1/f_forest_hr"))
  list(dir = d, adsl = adsl, tte = tt)
}

# the report's HR rows as the figure reads them
mr_rows <- function(s, var, lvl = "A", comparison = NULL) {
  writeLines(c("id: F-1", "kind: figure", "label: Forest", "template:",
               "  name: tflspec_v1/f_forest_hr", "  param: OS", "  by: TRT01A", "  ref_group: Placebo",
               if (!is.null(comparison)) paste0("  compare: [", comparison, "]"),
               paste0("  subgroup_vars: [", var, "]"), "  population: SAF", "  conditions:",
               sprintf("    - {subgroup: %s, subgroup_lvl: %s, where: !r %s == \"%s\"}", var, lvl, var, lvl)),
             file.path(s$dir, "spec", "outputs", "F-1.yml"))
  ard <- suppressMessages(as.data.frame(tfl_build_ard(tfl_read_study_spec(s$dir), dir = s$dir,
                                                      output_id = "F-1", save = FALSE)))
  tflspec:::.forest_hr_rows(ard, comparison)
}

# the ratios of each arm against `ref`; with `cmp`, the model of those two arms
# (SR1398: a figure's ratio is of the records of the two arms compared)
mr_cox <- function(d, ref = "Placebo", cmp = NULL) {
  d <- d[!is.na(d$AVAL), ]
  if (!is.null(cmp)) d <- d[d$TRT01A %in% c(ref, cmp), ]
  d$TRT01A <- stats::relevel(factor(d$TRT01A), ref)
  m <- summary(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d))$conf.int
  stats::setNames(m[, 1], sub("^TRT01A", "", rownames(m)))
}

test_that("SR1374: the reference arm absent, or with no event: NE, n as counted", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  s <- mr_study(withr::local_tempdir())
  # (all arms there: the rows are as survival's)
  r <- mr_rows(s, "G_NOREF", "B", comparison = "Drug 10")
  b <- s$tte[s$tte$G_NOREF == "B", ]
  expect_equal(r$estimate[r$level == "B"], unname(mr_cox(b, cmp = "Drug 10")["Drug 10"]), tolerance = 1e-6)
  expect_equal(r$estimate[r$level == "ALL"], unname(mr_cox(s$tte, cmp = "Drug 10")["Drug 10"]), tolerance = 1e-6)
  # the reference arm not in the subgroup: no ratio against another arm
  for (cmp in c("Drug 10", "Drug 20")) {
    r <- mr_rows(s, "G_NOREF", "A", comparison = cmp)
    a <- r[r$level == "A", ]
    expect_true(is.na(a$estimate)); expect_equal(a$txt, "NE")
    expect_equal(a$n_obs, sum(s$tte$G_NOREF == "A" & s$tte$TRT01A == cmp))
    expect_equal(r$estimate[r$level == "ALL"], unname(mr_cox(s$tte, cmp = cmp)[cmp]), tolerance = 1e-6)
  }
  # the reference arm there with no event
  r <- mr_rows(s, "G_NOEV", "A", comparison = "Drug 10")
  a <- r[r$level == "A", ]
  expect_equal(a$txt, "NE")
  expect_true(is.na(a$estimate))
  expect_equal(a$n_obs, sum(s$tte$G_NOEV == "A" & s$tte$TRT01A %in% c("Placebo", "Drug 10")))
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
    method.args = list(family = binomial), exponentiate = TRUE, .row = c(g = "x")), "reference P of arm")
  est <- no$stat[no$variable == "arm" & no$stat_name == "estimate"]
  expect_gt(length(est), 0L)
  expect_false(any(vapply(est, function(z) is.numeric(z) && is.finite(z), NA)))
})

test_that("SR1374: where a reference can be named the check acts, elsewhere the model is cardx's to the last digit", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  helpers <- new.env(parent = globalenv())
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = helpers)
  set.seed(4)
  d <- data.frame(ARMC = rep(c("Drug", "Placebo"), 40), AGE = round(rnorm(80, 60, 9)),
                  AVAL = rexp(80, .1), CNSR = rbinom(80, 1, .2), SEX = rep(c("F", "M"), each = 40))
  d$ARMF <- factor(d$ARMC, c("Placebo", "Drug"))
  S <- survival::Surv(d$AVAL, d$CNSR == 0)
  same <- function(f, dat = d, all = d) {
    a <- suppressMessages(helpers$ard_regression_checked(dat, f, method = "coxph", package = "survival",
                                                         exponentiate = TRUE, .all = all))
    b <- cardx::ard_regression(dat, formula = f, method = "coxph", package = "survival", exponentiate = TRUE)
    expect_identical(a$stat, b$stat)
    expect_true("estimate" %in% a$stat_name)
  }
  same(survival::Surv(AVAL, CNSR == 0) ~ ARMF)
  same(survival::Surv(AVAL, CNSR == 0) ~ ARMC)
  same(survival::Surv(AVAL, CNSR == 0) ~ AGE + ARMF)
  same(survival::Surv(AVAL, CNSR == 0) ~ AGE)
  same(survival::Surv(AVAL, CNSR == 0) ~ ARMF + survival::strata(SEX))
  same(survival::Surv(AVAL, CNSR == 0) ~ survival::strata(SEX) + ARMF)
  # the arm as text: its reference is the first value of the whole data
  sub <- d[d$ARMC == "Placebo", ]
  expect_message(no <- helpers$ard_regression_checked(sub, survival::Surv(AVAL, CNSR == 0) ~ ARMC, method = "coxph",
    package = "survival", exponentiate = TRUE, .all = d, .row = c(g = "x")), "reference Drug of ARMC has no usable record")
  expect_false("estimate" %in% no$stat_name)
  # a factor arm after a number: the arm is found, not the first term
  sub <- d[d$ARMC == "Drug", ]
  expect_message(no <- helpers$ard_regression_checked(sub, survival::Surv(AVAL, CNSR == 0) ~ AGE + ARMF, method = "coxph",
    package = "survival", exponentiate = TRUE, .all = d), "reference Placebo of ARMF")
  expect_false("estimate" %in% no$stat_name)
  # a covariate before the arm, three arms and none of the reference: the
  # model is cardx's, and a message says what the arm's ratios are against
  d$ARM3 <- factor(rep(c("Placebo", "Drug", "High", "Drug"), 20), c("Placebo", "Drug", "High"))
  d$SEXF <- factor(rep(c("F", "M"), 40)[order(rep(1:8, 10))])
  f <- survival::Surv(AVAL, CNSR == 0) ~ SEXF + ARM3
  expect_no_message(helpers$ard_regression_checked(d, f, method = "coxph", package = "survival", .all = d))
  expect_message(no <- helpers$ard_regression_checked(d[d$ARM3 != "Placebo", ], f, method = "coxph", package = "survival", .all = d),
                 "the reference Placebo of ARM3 has no usable record")
  est <- function(v) vapply(no$stat[no$variable == v & no$stat_name == "estimate"], function(z) is.numeric(z) && is.finite(z), NA)
  expect_false(any(est("ARM3")))   # the term's rows: no estimate
  expect_true(all(est("SEXF")))    # the other term's stay
})

test_that("SR1374: f_km's Cox item (no condition rows) gives no estimate when its reference arm has no event", {
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  s <- mr_study(withr::local_tempdir())
  suppressMessages(copy_series_templates(s$dir, "tflspec_v1/f_km"))
  tt <- s$tte
  tt$CNSR[tt$TRT01A == "Placebo"] <- 1L
  haven::write_xpt(tt, file.path(s$dir, "adam", "adtte.xpt"))
  writeLines(c("id: F-2", "kind: figure", "label: KM", "template:", "  name: tflspec_v1/f_km",
               "  param: OS", "  by: TRT01A", "  ref_group: Placebo", "  population: SAF",
               "  summary_stats: [hr]"),
             file.path(s$dir, "spec", "outputs", "F-2.yml"))
  expect_message(ard <- as.data.frame(tfl_build_ard(tfl_read_study_spec(s$dir), dir = s$dir,
                                                    output_id = "F-2", save = FALSE)),
                 "the reference Placebo of TRT01A has no event")
  cox <- ard[ard$analysis_id %in% "COX" & ard$stat_name %in% "estimate", ]
  expect_false(any(vapply(cox$stat, function(z) is.numeric(z) && is.finite(z), NA)))
})

test_that("SR1374: models by hand against cardx: equal where the term has ratios, none where its reference is missing", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  helpers <- new.env(parent = globalenv())
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = helpers)
  set.seed(4)
  d <- data.frame(ARMC = rep(c("Drug", "Placebo", "High"), 40), AGE = round(rnorm(120, 60, 9)),
                  SEX = rep(c("F", "M"), 60), AVAL = rexp(120, .1), CNSR = rbinom(120, 1, .2))
  d$ARMF <- factor(d$ARMC, c("Placebo", "Drug", "High"))
  d$SEXF <- factor(d$SEX)
  stat <- function(a, v) {
    k <- a$variable == v & a$stat_name %in% c("estimate", "conf.low", "conf.high", "p.value")
    vapply(a$stat[k], function(z) if (is.numeric(z)) z else NA_real_, 0)
  }
  run <- function(dat, rhs, ...) {
    f <- stats::as.formula(paste("survival::Surv(AVAL, CNSR == 0) ~", rhs))
    list(a = suppressMessages(helpers$ard_regression_checked(dat, f, method = "coxph", package = "survival",
                                                             exponentiate = TRUE, .all = d)),
         b = cardx::ard_regression(dat, formula = f, method = "coxph", package = "survival", exponentiate = TRUE))
  }
  no_placebo <- d[d$ARMC != "Placebo", ]
  men <- d[d$SEX == "M", ]
  # (label, rows, formula, the variables whose rows equal cardx's, the variables with no estimate)
  cases <- list(
    list("factor, all arms", d, "ARMF", "ARMF", NULL),
    list("text, all arms", d, "ARMC", "ARMC", NULL),
    list("AGE + arm", d, "AGE + ARMF", c("AGE", "ARMF"), NULL),
    list("AGE only", d, "AGE", "AGE", NULL),
    list("strata + arm", d, "survival::strata(SEX) + ARMF", "ARMF", NULL),
    list("covariate before the arm", d, "SEXF + ARMF", c("SEXF", "ARMF"), NULL),
    list("arm and SEX", d, "ARMF * SEXF", "ARMF", NULL),
    list("no placebo, factor", no_placebo, "ARMF", NULL, "ARMF"),
    list("no placebo, AGE + arm", no_placebo, "AGE + ARMF", "AGE", "ARMF"),
    list("no Drug (the text's reference)", d[d$ARMC != "Drug", ], "ARMC", NULL, "ARMC"),
    list("women only, arm + SEX", d[d$SEX == "F", ], "ARMF + SEXF", c("ARMF", "SEXF"), NULL),
    list("no placebo, SEX + arm", no_placebo, "SEXF + ARMF", "SEXF", "ARMF"),
    list("men only, arm + SEX", men, "ARMF + SEXF", "ARMF", NULL),
    list("men only, SEX + arm", men, "SEXF + ARMF", "ARMF", NULL),
    list("men only, AGE + SEX + arm", men, "AGE + SEXF + ARMF", c("AGE", "ARMF"), NULL))
  for (cs in cases) {
    m <- run(cs[[2]], cs[[3]])
    for (v in cs[[4]]) expect_identical(stat(m$a, v), stat(m$b, v), info = paste(cs[[1]], v))
    for (v in cs[[5]]) expect_false(any(is.finite(stat(m$a, v))), info = paste(cs[[1]], v))
  }
  # a covariate with one value in the subgroup: glm stops in cardx, the model goes without it, said
  g <- d
  g$RESP <- rbinom(120, 1, .4)
  gm <- g[g$SEX == "M", ]
  expect_message(a <- helpers$ard_regression_checked(gm, RESP ~ SEXF + ARMF, method = "glm",
    method.args = list(family = binomial), .all = g), "fitted without it")
  b <- cardx::ard_regression(gm, formula = RESP ~ ARMF, method = "glm", method.args = list(family = binomial))
  expect_identical(stat(a, "ARMF"), stat(b, "ARMF"))
  # a coefficient that runs to infinity: the model's own warning comes through
  e <- d
  e$RARE <- factor(ifelse(seq_len(nrow(e)) %in% which(e$CNSR == 1)[1:3], "yes", "no"))
  e$CNSR[e$RARE == "yes"] <- 1
  seen <- character()
  a <- withCallingHandlers(suppressMessages(helpers$ard_regression_checked(e, survival::Surv(AVAL, CNSR == 0) ~ ARMF + RARE,
    method = "coxph", package = "survival", .all = e)),
    warning = function(w) { seen <<- c(seen, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_true(any(grepl("may be infinite", c(seen, unlist(a$warning)))))
})
