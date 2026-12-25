# With `compare`, f_forest_hr's hazard ratio, interval and N come from the
# records of the two arms compared (`ref_group` and `compare`), in a study of
# three arms as well as two.  Fictional data: Drug X's subjects split into
# Drug X and Drug Y, Control as it is; the study's values are the codes P, A, B
# with a code list (`ref_group` and `compare` are the data's values).

# the values are codes; the code list shows them as the arms' names
f2_labels <- c("codelists:", "  TRT01A: [{value: P, label: Control}, {value: A, label: Drug X}, {value: B, label: Drug Y}]")

f2_study <- function(reports, three = TRUE, tpl = "tflspec_v1/f_forest_hr") {
  d <- tempfile("f2")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  e <- new.env()
  utils::data(list = c("adsl", "adtte"), package = "tflspec", envir = e)
  ids <- as.character(e$adsl$USUBJID[as.character(e$adsl$TRT01A) %in% "Drug X"])
  y <- ids[seq_along(ids) %% 2L == 0L]
  for (nm in c("adsl", "adtte")) {
    x <- as.data.frame(e[[nm]])
    for (v in intersect(c("TRT01A", "TRT01P"), names(x))) {
      a <- as.character(x[[v]])
      # (the study's values are codes, shown by a code list: P Control, A Drug X, B Drug Y)
      code <- ifelse(a %in% "Control", "P", ifelse(a %in% "Drug X", "A", NA_character_))
      if (three) code[as.character(x$USUBJID) %in% y & a %in% "Drug X"] <- "B"
      x[[v]] <- code
    }
    haven::write_xpt(x, file.path(d, "adam", paste0(nm, ".xpt")))
  }
  invisible(.test_study_init(d, adam = "adam", study_id = "F2"))
  invisible(suppressMessages(copy_series_templates(d, tpl)))
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (k in names(reports)) {
    writeLines(c(paste0("id: ", k), "kind: figure", paste("label:", k), reports[[k]], f2_labels),
               file.path(out, paste0(k, ".yml")))
  }
  d
}

f2_ard <- function(d, id) {
  st <- tfl_read_study_spec(d)
  local({
    w <- setwd(d)
    on.exit(setwd(w))
    out <- NULL
    utils::capture.output(out <- suppressWarnings(suppressMessages(tfl_build_ard(st, output_id = id))))
    out
  })
}

f2_base <- c("template:", "  name: tflspec_v1/f_forest_hr", "  population: ITT", "  param: OS",
             "  by: TRT01A", "  subgroup_vars: [SEX]", "  ref_group: P",
             "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}")

# plain coxph on the records of the arms: HR, interval, N of the model
f2_cox <- function(adtte, arms, where = rep(TRUE, nrow(adtte))) {
  x <- adtte[adtte$PARAMCD == "OS" & adtte$ITTFL == "Y" & adtte$TRT01A %in% arms & where, , drop = FALSE]
  x$g <- stats::relevel(factor(x$TRT01A, levels = arms), ref = arms[[1L]])
  m <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ g, data = x)
  s <- summary(m, conf.int = 0.95)$conf.int
  c(estimate = s[1L, 1L], conf.low = s[1L, 3L], conf.high = s[1L, 4L], n = nrow(x))
}

f2_rows <- function(ard, comparison) {
  r <- tflspec:::.forest_hr_rows(ard, comparison)
  r[, c("subgroup", "level", "estimate", "conf.low", "conf.high", "n_obs")]
}

test_that("SR1398 f_forest_hr with compare: HR, interval and N are the two arms' records, as plain coxph, overall and in a subgroup (three arms)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- f2_study(list(`F-PAIR` = c(f2_base, "  compare: [B]"), `F-ALL` = f2_base))
  adtte <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt")))
  expect_true(all(c("A", "B", "P") %in% adtte$TRT01A))
  r <- f2_rows(f2_ard(d, "F-PAIR"), "B")
  all_row <- r[r$subgroup == "ALL", ]
  f_row <- r[r$subgroup == "SEX" & r$level == "F", ]
  w_all <- f2_cox(adtte, c("P", "B"))
  w_f <- f2_cox(adtte, c("P", "B"), adtte$SEX == "F")
  expect_equal(unname(unlist(all_row[, c("estimate", "conf.low", "conf.high")])),
               unname(w_all[c("estimate", "conf.low", "conf.high")]), tolerance = 1e-6)
  expect_equal(all_row$n_obs, unname(w_all[["n"]]))
  expect_equal(unname(unlist(f_row[, c("estimate", "conf.low", "conf.high")])),
               unname(w_f[c("estimate", "conf.low", "conf.high")]), tolerance = 1e-6)
  expect_equal(f_row$n_obs, unname(w_f[["n"]]))
  # (N is not all three arms')
  expect_lt(all_row$n_obs, sum(adtte$PARAMCD == "OS" & adtte$ITTFL == "Y"))
  # (the figure too, the code list's third group still in the subjects' data)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "F-PAIR.yml")), st)
  withr::with_dir(d, {
    ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, output_id = "F-PAIR")))
    p <- suppressWarnings(suppressMessages(tfl_content_run(ro, list(adsl = as.data.frame(haven::read_xpt("adam/adsl.xpt")),
                                                                      adtte = adtte, ard = ard), study = st)))
  })
  expect_s3_class(p, "ggplot")
  # (the arms of the other pair: Drug X against Control, as its own pair)
  r2 <- f2_rows(f2_ard(f2_study(list(`F-PAIR` = c(f2_base, "  compare: [A]")), TRUE) -> d2, "F-PAIR"), "A")
  a2 <- as.data.frame(haven::read_xpt(file.path(d2, "adam", "adtte.xpt")))
  expect_equal(r2$estimate[r2$subgroup == "ALL"], unname(f2_cox(a2, c("P", "A"))[["estimate"]]), tolerance = 1e-6)
})

test_that("SR1413 f_forest_hr without compare: three groups, every group against the control group, each pair from its two groups' records", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- f2_study(list(`F-ALL` = f2_base, `F-BOTH` = c(f2_base, "  compare: [A, B]")))
  adtte <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt")))
  r <- tflspec:::.forest_hr_rows(f2_ard(d, "F-ALL"))
  expect_setequal(attr(r, "comparison"), c("A", "B"))
  for (arm in c("A", "B")) {
    x <- r[r$comparison == arm & r$subgroup == "ALL", ]
    w <- f2_cox(adtte, c("P", arm))
    expect_equal(x$estimate, unname(w[["estimate"]]), tolerance = 1e-6)
    expect_equal(x$n_obs, unname(w[["n"]]))
  }
  # (compare naming both groups: the same rows)
  both <- tflspec:::.forest_hr_rows(f2_ard(d, "F-BOTH"))
  expect_equal(both[, c("comparison", "subgroup", "level", "estimate", "n_obs")],
               r[, c("comparison", "subgroup", "level", "estimate", "n_obs")], ignore_attr = TRUE)
})

test_that("SR1413 f_forest_hr ties (SR1449 of f_km): with two comparisons, every pair's Cox model has the ties method (exact is coxph's exact for each pair)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- f2_study(list(`F-EX` = c(f2_base, "  ties: exact"), `F-EF` = f2_base))
  f <- file.path(d, "adam", "adtte.xpt")
  adtte <- as.data.frame(haven::read_xpt(f))
  adtte$AVAL <- round(adtte$AVAL / 60) * 60 + 1   # (many tied times)
  haven::write_xpt(adtte, f)
  pair <- function(arm, ties) {
    x <- adtte[adtte$PARAMCD == "OS" & adtte$ITTFL == "Y" & adtte$TRT01A %in% c("P", arm), , drop = FALSE]
    x$g <- stats::relevel(factor(x$TRT01A, levels = c("P", arm)), ref = "P")
    unname(exp(stats::coef(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ g, data = x, ties = ties))))
  }
  ex <- tflspec:::.forest_hr_rows(f2_ard(d, "F-EX"))
  ef <- tflspec:::.forest_hr_rows(f2_ard(d, "F-EF"))
  for (arm in c("A", "B")) {
    expect_equal(ex$estimate[ex$comparison == arm & ex$subgroup == "ALL"], pair(arm, "exact"), tolerance = 1e-6)
    expect_equal(ef$estimate[ef$comparison == arm & ef$subgroup == "ALL"], pair(arm, "efron"), tolerance = 1e-6)
  }
  expect_false(isTRUE(all.equal(pair("A", "exact"), pair("A", "efron"), tolerance = 1e-9)))
})

test_that("SR1414 f_forest_hr through the template: compare_layout colours is one figure, pages one for each comparison (three groups)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers", "patchwork")) skip_if_not_installed(p)
  d <- f2_study(list(`F-COL` = f2_base, `F-PG` = c(f2_base, "  compare_layout: pages"),
                     `F-PN` = c(f2_base, "  compare_layout: panels")))
  st <- tfl_read_study_spec(d)
  fig <- function(id) {
    ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), st)
    withr::with_dir(d, {
      ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, output_id = id)))
      suppressWarnings(suppressMessages(tfl_content_run(ro, list(adsl = as.data.frame(haven::read_xpt("adam/adsl.xpt")),
        adtte = as.data.frame(haven::read_xpt("adam/adtte.xpt")), ard = ard), study = st)))
    })
  }
  expect_s3_class(fig("F-COL"), "ggplot")
  pages <- fig("F-PG")
  expect_length(pages, 2L)
  expect_true(all(vapply(pages, inherits, NA, "ggplot")))
  expect_s3_class(fig("F-PN"), "patchwork")
})

test_that("SR1398 f_forest_hr in a study of two arms: with compare the ARD is the one without it", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- f2_study(list(`F-A` = f2_base, `F-B` = c(f2_base, "  compare: [A]")), three = FALSE)
  a <- f2_ard(d, "F-A")
  b <- f2_ard(d, "F-B")
  # (the report's own id apart)
  # (the formats' functions hold the id too: the cells' values are compared)
  drop <- function(x) { x <- as.data.frame(x); x[setdiff(names(x), c("output_id", "fmt_fun", "fmt_fn"))] }
  expect_identical(drop(a), drop(b))
})

test_that("SR1398 SR1390 a compare group no record has stops, naming every group of the data (before the cut)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- f2_study(list(`F-BAD` = c(f2_base, "  compare: [Placebo]"),
                     `F-BADREF` = c(sub("ref_group: P", "ref_group: Placebo", f2_base, fixed = TRUE), "  compare: [B]")))
  first <- function(id) {
    e <- tryCatch(f2_ard(d, id), error = function(e) conditionMessage(e))
    strsplit(e, "\n")[[1L]][[1L]]
  }
  expect_identical(first("F-BAD"),
                   "Give the comparison group in `compare`: the groups of TRT01A in the data are A, P, B.")
  expect_match(first("F-BADREF"), "Give the reference group in `ref_group`: the groups of TRT01A in the data are", fixed = TRUE)
  expect_match(first("F-BADREF"), "B", fixed = TRUE)
})

test_that("SR1398 f_forest_hr with compare: n_by_arm of a third arm is empty, min_events counts the two arms", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- f2_study(list(`F-PAIR` = c(f2_base, "  compare: [B]")))
  ard <- f2_ard(d, "F-PAIR")
  r <- tflspec:::.forest_hr_rows(ard, "B", n_by_arm = c("P", "B", "A"))
  # (the arms of the pair have events / subjects, the arm cut away none)
  expect_match(r$n_arm1[r$subgroup == "ALL"], "^[0-9]+/[0-9]+$")
  expect_match(r$n_arm2[r$subgroup == "ALL"], "^[0-9]+/[0-9]+$")
  expect_identical(r$n_arm3[r$subgroup == "ALL"], "")
  adtte <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt")))
  x <- adtte[adtte$PARAMCD == "OS" & adtte$ITTFL == "Y" & adtte$TRT01A %in% c("P", "B"), ]
  ev <- sum(x$CNSR == 0)
  big <- tflspec:::.forest_hr_rows(ard, "B", min_events = ev + 1)
  small <- tflspec:::.forest_hr_rows(ard, "B", min_events = ev)
  expect_identical(big$txt[big$subgroup == "ALL"], "NC")
  expect_false(identical(small$txt[small$subgroup == "ALL"], "NC"))
})

# ---- f_km: a hazard ratio of each group against the reference, from the two groups' records

f2_km <- function(ard) {
  a <- as.data.frame(ard[ard$analysis_id %in% "COX", , drop = FALSE])
  lv <- vapply(a$variable_level, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  nm <- vapply(a$stat_name, as.character, "")
  val <- vapply(a$stat, function(v) if (length(v)) suppressWarnings(as.numeric(v[[1L]])) else NA_real_, 0)
  list(lv = lv, nm = nm, val = val)
}
f2_km_get <- function(k, g, s) unname(k$val[k$lv == g & k$nm == s][1L])

f2_km_pair <- function(adtte, ref, g, strata = FALSE) {
  x <- adtte[adtte$PARAMCD == "OS" & adtte$SAFFL == "Y" & adtte$TRT01A %in% c(ref, g), , drop = FALSE]
  x$grp <- stats::relevel(factor(x$TRT01A), ref = ref)
  f <- if (strata) survival::Surv(AVAL, CNSR == 0) ~ grp + survival::strata(SEX) else survival::Surv(AVAL, CNSR == 0) ~ grp
  s <- summary(survival::coxph(f, data = x), conf.int = 0.95)$conf.int
  c(estimate = s[1L, 1L], conf.low = s[1L, 3L], conf.high = s[1L, 4L])
}

test_that("SR1397 f_km hr and hr_ci: each group against the reference from the two groups' records, with and without strata (three groups)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  km <- function(extra = character()) c("template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A",
                                       "  population: SAF", "  ref_group: B", "  summary_stats: [hr, hr_ci]", extra)
  d <- f2_study(list(`F-K` = km(), `F-KS` = km("  strata: [SEX]")), tpl = "tflspec_v1/f_km")
  adtte <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt")))
  for (id in c("F-K", "F-KS")) {
    k <- f2_km(f2_ard(d, id))
    st <- id == "F-KS"
    for (g in c("P", "A")) {
      w <- f2_km_pair(adtte, "B", g, st)
      expect_equal(c(f2_km_get(k, g, "estimate"), f2_km_get(k, g, "conf.low"), f2_km_get(k, g, "conf.high")),
                   unname(w), tolerance = 1e-6)
    }
    # (the reference's row once, as the first level of every pair)
    expect_identical(sum(k$lv == "B" & k$nm == "reference_row"), 1L)
  }
})

test_that("SR1397 f_km in a study of two groups: the one model of the two, as plain coxph", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- f2_study(list(`F-K` = c("template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A",
                               "  population: SAF", "  ref_group: P", "  summary_stats: [hr, hr_ci]")),
                three = FALSE, tpl = "tflspec_v1/f_km")
  adtte <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt")))
  k <- f2_km(f2_ard(d, "F-K"))
  w <- f2_km_pair(adtte, "P", "A")
  expect_equal(f2_km_get(k, "A", "estimate"), unname(w[["estimate"]]), tolerance = 1e-6)
})

test_that("SR1397 ard_regression_checked(.pairs =): two groups as without it; an empty level, a pair with no event, a reference that is not the first level", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  set.seed(7)
  d <- data.frame(t = stats::rexp(150), ev = stats::rbinom(150, 1, 0.7),
                  g = factor(rep(c("A", "B", "C"), each = 50), levels = c("A", "B", "C", "Z")))
  f <- survival::Surv(t, ev == 0) ~ g
  two <- droplevels(d[d$g != "C", ])
  expect_identical(e$ard_regression_checked(two, f, method = "coxph", package = "survival", exponentiate = TRUE, .pairs = "A"),
                   e$ard_regression_checked(two, f, method = "coxph", package = "survival", exponentiate = TRUE))
  # (a level nobody has, Z: no row; B and C each against A; A once)
  r <- as.data.frame(e$ard_regression_checked(d, f, method = "coxph", package = "survival", exponentiate = TRUE, .pairs = "A"))
  lv <- vapply(r$variable_level, function(v) as.character(v[[1L]]), "")
  expect_false("Z" %in% lv)
  expect_setequal(unique(lv), c("A", "B", "C"))
  expect_identical(sum(lv == "A" & r$stat_name == "reference_row"), 1L)
  est <- function(l) r$stat[[which(lv == l & r$stat_name == "estimate")]]
  for (l in c("B", "C")) {
    x <- droplevels(d[d$g %in% c("A", l), ])
    expect_equal(est(l), unname(summary(survival::coxph(f, data = x))$conf.int[1L, 1L]), tolerance = 1e-6)
  }
  # (the reference not the first level: B against C, A against C)
  r2 <- as.data.frame(e$ard_regression_checked(d, f, method = "coxph", package = "survival", exponentiate = TRUE, .pairs = "C"))
  lv2 <- vapply(r2$variable_level, function(v) as.character(v[[1L]]), "")
  expect_setequal(unique(lv2), c("A", "B", "C"))
  x <- droplevels(d[d$g %in% c("C", "B"), ]); x$g <- stats::relevel(x$g, ref = "C")
  expect_equal(r2$stat[[which(lv2 == "B" & r2$stat_name == "estimate")]],
               unname(summary(survival::coxph(f, data = x))$conf.int[1L, 1L]), tolerance = 1e-6)
  # (a pair with no event in B: B has no estimate, C keeps its own)
  d$ev[d$g == "B"] <- 1L
  r3 <- suppressWarnings(suppressMessages(as.data.frame(e$ard_regression_checked(d, f, method = "coxph", package = "survival",
                                                               exponentiate = TRUE, .pairs = "A"))))
  lv3 <- vapply(r3$variable_level, function(v) as.character(v[[1L]]), "")
  expect_true(is.na(r3$stat[[which(lv3 == "B" & r3$stat_name == "estimate")]]))
  expect_false(is.na(r3$stat[[which(lv3 == "C" & r3$stat_name == "estimate")]]))
})
