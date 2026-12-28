# ard_adjusted_means() (method adjusted_means): an ANCOVA's and an MMRM's
# adjusted means and their differences from a control group (SR1503 to SR1505),
# against emmeans called directly and against a published SAS output

am_fn <- function(...) suppressMessages(suppressWarnings(.helpers_env()$ard_adjusted_means(...)))
# one statistic of the records, named "<group> <visit>"
am_stat <- function(a, variable, stat) {
  a <- as.data.frame(a)
  a <- a[a$variable == variable & a$stat_name == stat, ]
  stats::setNames(unlist(a$stat), trimws(paste(unlist(a$group1_level), if (!is.null(a$group2_level)) unlist(a$group2_level))))
}
am_skip <- function(mmrm = FALSE) for (p in c("cards", "dplyr", "emmeans", if (mmrm) "mmrm")) skip_if_not_installed(p)

# 60 subjects, three groups; a response is missing in every seventh
am_data <- function() {
  i <- 1:60
  d <- data.frame(USUBJID = sprintf("S%02d", i), TRT01A = c("Placebo", "Low", "High")[i %% 3 + 1], SEX = ifelse(i %% 5 < 2, "F", "M"),
                  BASE = 40 + (i * 7) %% 23)
  d$CHG <- c(Placebo = 0, Low = 2, High = 5)[d$TRT01A] + 3 * (d$SEX == "M") - 0.2 * d$BASE + (i * 11) %% 7
  d$CHG[i %% 7 == 0] <- NA
  d
}

test_that("SR1503 SR1504: an ANCOVA is what emmeans gives called directly, for three groups; n the subjects analysed", {
  am_skip()
  d <- am_data()
  a <- am_fn(d, CHG ~ TRT01A + SEX + BASE, ref_group = "Placebo")
  fit <- lm(CHG ~ TRT01A + SEX + BASE, d)
  em <- emmeans::emmeans(fit, "TRT01A")
  m <- as.data.frame(summary(em))
  expect_equal(am_stat(a, "adj_mean", "estimate"), setNames(m$emmean, m$TRT01A))
  expect_equal(unname(am_stat(a, "adj_mean", "conf.low")), m$lower.CL)
  expect_identical(am_stat(a, "adj_mean", "n"), c(tapply(!is.na(d$CHG), d$TRT01A, sum)) * 1)
  p <- as.data.frame(summary(emmeans::contrast(em, "trt.vs.ctrl", ref = 3, adjust = "none"), infer = TRUE))
  expect_equal(am_stat(a, "adj_diff", "estimate"), setNames(p$estimate, c("High", "Low")))
  for (s in list(c("conf.high", "upper.CL"), c("p.value", "p.value"), c("std.error", "SE"))) {
    expect_equal(unname(am_stat(a, "adj_diff", s[1L])), p[[s[2L]]])
  }
  # the control's column: one record, blank
  none <- as.data.frame(a)
  expect_identical(unlist(none$group1_level[none$stat_name == "none"]), "Placebo")
  # compare: these groups, in this order; proportional weights as emmeans' own
  b <- am_fn(d, CHG ~ TRT01A + SEX + BASE, ref_group = "Placebo", compare = "Low", weights = "proportional")
  expect_identical(names(am_stat(b, "adj_diff", "estimate")), "Low")
  expect_equal(unname(am_stat(b, "adj_mean", "estimate")), as.data.frame(emmeans::emmeans(fit, "TRT01A", weights = "proportional"))$emmean)
})

test_that("SR1504: weights not written is emmeans' \"equal\"; \"proportional\" gives other means when a factor's levels are unequal", {
  am_skip()
  d <- am_data()
  n <- table(d$SEX[!is.na(d$CHG)])
  expect_false(n[["F"]] == n[["M"]])
  f <- CHG ~ TRT01A + SEX + BASE
  em <- function(w) as.data.frame(emmeans::emmeans(lm(f, d), "TRT01A", weights = w))$emmean
  none <- unname(am_stat(am_fn(d, f, ref_group = "Placebo"), "adj_mean", "estimate"))
  prop <- unname(am_stat(am_fn(d, f, ref_group = "Placebo", weights = "proportional"), "adj_mean", "estimate"))
  expect_equal(none, em("equal"))
  expect_equal(prop, em("proportional"))
  expect_true(all(abs(none - prop) > 0.05))
})

test_that("SR1503 SR1504: an MMRM by visit is SAS's published output (PROC MIXED, REML, TYPE=UN, DDFM=SATTERTHWAITE)", {
  am_skip(mmrm = TRUE)
  # (the output of LSMEANS AVISIT*ARMCD / PDIFF=ALL CL for mmrm's fev_data, in the mmrm package's repository:
  # github.com/openpharma/mmrm, design/SAS/sas_log_reml.txt)
  a <- am_fn(mmrm::fev_data, FEV1 ~ RACE + SEX + ARMCD * AVISIT, ref_group = "PBO", by = "ARMCD", visit = "AVISIT",
             model = "mmrm", df = "satterthwaite")
  sas <- function(...) setNames(c(...), paste("TRT", paste0("VIS", 1:4)))
  near <- function(stat, x) expect_true(all(abs(am_stat(a, "adj_diff", stat)[names(x)] - x) < 6e-4), info = stat)
  near("estimate", sas(3.7745, 3.7322, 3.0806, 4.3985))
  near("std.error", sas(1.0741, 0.8588, 0.6896, 1.6805))
  near("conf.low", sas(1.6517, 2.0348, 1.7164, 1.0746))
  near("conf.high", sas(5.8974, 5.4296, 4.4448, 7.7225))
  expect_equal(round(am_stat(a, "adj_diff", "p.value")[c("TRT VIS1", "TRT VIS4")], 4), c("TRT VIS1" = 0.0006, "TRT VIS4" = 0.0099))
  m <- am_stat(a, "adj_mean", "estimate")
  expect_true(all(abs(m[paste("PBO", paste0("VIS", 1:4))] - c(33.3318, 38.1715, 43.6740, 48.3855)) < 6e-4))
  expect_true(all(abs(m[paste("TRT", paste0("VIS", 1:4))] - c(37.1063, 41.9037, 46.7546, 52.7841)) < 6e-4))
})

test_that("SR1503: the MMRM's default is Kenward-Roger, its linear form for \"us\", the full one for another structure", {
  am_skip(mmrm = TRUE)
  fev <- mmrm::fev_data
  for (k in list(c("us", "Kenward-Roger-Linear"), c("ar1h", "Kenward-Roger"))) {
    a <- am_fn(fev, FEV1 ~ ARMCD * AVISIT + FEV1_BL, ref_group = "PBO", visit = "AVISIT", covariance = k[1L])
    form <- as.formula(sprintf("FEV1 ~ ARMCD * AVISIT + FEV1_BL + %s(AVISIT | USUBJID)", k[1L]))
    fit <- do.call(mmrm::mmrm, list(form, data = fev, method = "Kenward-Roger", vcov = k[2L]))
    em <- emmeans::emmeans(fit, ~ ARMCD | AVISIT)
    p <- as.data.frame(summary(emmeans::contrast(em, "trt.vs.ctrl", ref = 1), infer = TRUE, adjust = "none"))
    expect_equal(unname(am_stat(a, "adj_diff", "std.error")), p$SE, info = k[1L])
    expect_equal(unname(am_stat(a, "adj_diff", "p.value")), p$p.value, info = k[1L])
  }
})

test_that("SR1503 SR1505: what the function can't do stops, and says what to write", {
  am_skip()
  d <- am_data()
  f <- .helpers_env()$ard_adjusted_means
  expect_error(f(d, CHG ~ TRT01A + BASE, "Nobody"), "control group Nobody has no record in the model; TRT01A has: High, Low, Placebo")
  expect_error(f(d, CHG ~ TRT01A + BASE, "Placebo", compare = "Placebo"), "names the control group itself")
  expect_error(f(d, CHG ~ TRT01A + SEX, "Placebo", visit = "SEX"), "needs model = \"mmrm\"")
  expect_error(f(d, CHG ~ TRT01A + us(SEX | USUBJID), "Placebo"), "the covariance is `covariance`")
  expect_message(suppressWarnings(f(d, CHG ~ TRT01A * BASE, "Placebo")), "depends on BASE")
  expect_warning(f(d, CHG ~ TRT01A + SEX, "Placebo"), "averages over the 2 levels of SEX")
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(f(d, CHG ~ TRT01A + BASE, "Placebo"), "needs the package emmeans; install.packages")
})

test_that("SR1503: the covariance is one of mmrm's words, no other text", {
  skip_if_not_installed("mmrm")
  skip_if_not_installed("emmeans")
  d <- data.frame(USUBJID = rep(letters[1:8], each = 2L), TRT01A = rep(c("A", "B"), each = 8L), AVISIT = c("v1", "v2"), CHG = 1:16)
  for (k in list("I(1) + us", "un", c("us", "cs"))) {
    expect_error(am_fn(d, CHG ~ TRT01A * AVISIT, ref_group = "A", visit = "AVISIT", covariance = k), "`covariance` is one of \"us\"", fixed = TRUE)
  }
  # (all that mmrm has)
  b <- as.list(body(.helpers_env()$ard_adjusted_means))
  covs <- eval(Find(function(e) is.call(e) && identical(e[[2L]], quote(covs)), b)[[3L]])
  expect_setequal(covs, unique(unlist(lapply(c("abbr", "habbr"), mmrm::cov_types))))
})

test_that("SR1503: an MMRM that does not converge stops, naming the structure and what can be written", {
  am_skip(mmrm = TRUE)
  few <- droplevels(mmrm::fev_data[mmrm::fev_data$USUBJID %in% unique(mmrm::fev_data$USUBJID)[1:6], ])
  expect_error(am_fn(few, FEV1 ~ ARMCD * AVISIT, ref_group = "PBO", visit = "AVISIT", covariance = "us"),
               "MMRM with the covariance \"us\" gave no result.*covariance = \"toeph\"")
})

test_that("SR1503 SR1505: the item in a report: its program carries the function and runs in an R without tflspec", {
  skip_on_cran()
  am_skip()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  x <- am_data()
  haven::write_xpt(cbind(STUDYID = "AM", x[1:3], TRT01P = x$TRT01A, SAFFL = "Y", x[c("BASE", "CHG")]), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "AM-1"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("spec_version: 3", "id: AM", "kind: table", "label: Adjusted means",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}", "analysis:",
               "  - {id: BIGN, method: categorical, data: adsl_sub, variables: [TRT01A]}",
               "  - {id: ANC, method: adjusted_means, data: adsl_sub, args: !r 'formula = CHG ~ TRT01A + BASE, ref_group = \"Placebo\"'}",
               "content:", "  - table_plan: {cols: TRT01A, rows: {stat: variable}}",
               "  - plan_cells: {adj_mean: \"{estimate:.2f}\", adj_diff: \"{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})\"}"),
             file.path(d, "spec", "outputs", "AM.yml"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  expect_identical(ck$message[ck$level == "error"], character())
  code <- suppressMessages(suppressWarnings(tfl_ard_code(tfl_read_study_spec(d), output_id = "AM", save = FALSE, dir = d)))
  expect_false(any(grepl("tflspec::", code, fixed = TRUE)))
  withr::local_dir(d)
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  writeLines(c(code, "stopifnot(!'tflspec' %in% loadedNamespaces())", "saveRDS(ard, 'ard.rds')"), "prog.R")
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), "prog.R", stdout = TRUE, stderr = TRUE))
  expect_true(file.exists("ard.rds"), info = paste(utils::tail(out, 5L), collapse = "\n"))
  got <- am_stat(readRDS("ard.rds"), "adj_diff", "estimate")
  want <- am_stat(am_fn(x, CHG ~ TRT01A + BASE, ref_group = "Placebo"), "adj_diff", "estimate")
  expect_equal(got[names(want)], want)
})
