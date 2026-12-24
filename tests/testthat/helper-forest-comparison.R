# Data and an ARD for forest_hr()'s comparisons: three arms (P reference, A, B),
# a Cox model of each pair from its two arms' records only (the study helper's
# ard_regression_checked(.pairs = )), overall and by SEX, tagged as the HR
# analysis' rows (group1 = subgroup, group2 = subgroup_lvl).
fc_data <- function(n = 240L, arms = c("P", "A", "B")) {
  set.seed(11)
  a <- rep(arms, length.out = n)
  data.frame(USUBJID = seq_len(n), TRT = factor(a, levels = arms),
             SEX = rep(c("F", "M"), length.out = n)[sample.int(n)],
             AVAL = stats::rexp(n, ifelse(a == "P", 0.12, 0.07)), CNSR = stats::rbinom(n, 1L, 0.3))
}

fc_ard <- function(d = fc_data(), arms = levels(d$TRT)) {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  d <- d[d$TRT %in% arms, , drop = FALSE]
  d$TRT <- factor(as.character(d$TRT), levels = arms)
  conds <- list(list("ALL", "ALL", rep(TRUE, nrow(d))), list("SEX", "F", d$SEX == "F"), list("SEX", "M", d$SEX == "M"))
  parts <- lapply(conds, function(cn) {
    x <- d[cn[[3L]], , drop = FALSE]
    a <- suppressMessages(e$ard_regression_checked(x, survival::Surv(AVAL, CNSR == 0) ~ TRT, method = "coxph",
                                                   package = "survival", exponentiate = TRUE,
                                                   .pairs = if (length(arms) > 2L) arms[[1L]], .all = d))
    a <- as.data.frame(a)
    a$group1 <- "subgroup"; a$group1_level <- list(cn[[1L]]); a$group2 <- "subgroup_lvl"; a$group2_level <- list(cn[[2L]])
    a
  })
  out <- do.call(rbind, lapply(parts, function(a) { a$fmt_fun <- NULL; a$warning <- NULL; a$error <- NULL; a }))
  out$analysis_id <- "HR"
  out
}

# plain coxph of two arms' records: HR, interval, N
fc_cox <- function(d, arm, ref = "P", where = rep(TRUE, nrow(d))) {
  x <- d[d$TRT %in% c(ref, arm) & where, , drop = FALSE]
  x$g <- factor(as.character(x$TRT), levels = c(ref, arm))
  s <- summary(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ g, data = x))$conf.int
  c(estimate = s[1L, 1L], conf.low = s[1L, 3L], conf.high = s[1L, 4L], n = nrow(x))
}
