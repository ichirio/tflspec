# ancova: the change from baseline at one visit, LS means and their difference

an_args <- list(population = "SAF", data = "ADVS", param = "SYSBP", visit = "CYCLE 2 DAY 1")

# a third arm: half of Drug X's subjects as Drug Y
an_three <- function(x) {
  ids <- sort(unique(adsl$USUBJID[adsl$TRT01A == "Drug X"]))
  y <- ids[seq_along(ids) %% 2L == 0L]
  x$TRT01A <- as.character(x$TRT01A)
  x$TRT01A[x$USUBJID %in% y] <- "Drug Y"
  x
}
an_arms <- function(three) if (three) c("Control", "Drug X", "Drug Y") else c("Control", "Drug X")
an_data <- function(shift = 0, three = FALSE) {
  saf <- adsl$USUBJID[adsl$SAFFL == "Y"]
  d <- advs[advs$USUBJID %in% saf & advs$PARAMCD == "SYSBP" & advs$AVISIT == "CYCLE 2 DAY 1", ]
  if (three) d <- an_three(d)
  # the arms' order of a code list: Control (the reference) first
  d$TRT01A <- factor(d$TRT01A, levels = an_arms(three))
  d$CHG[d$TRT01A == "Drug X"] <- d$CHG[d$TRT01A == "Drug X"] + shift
  d
}
# the program's fmt_pvalue() (inst/helpers/study_helpers.R): <0.001, else
# 3 decimals by the study's rounding (rtfreporter::round_num())
an_pvalue <- function(x) {
  txt <- sprintf("%.3f", rtfreporter::round_num(x, 3L))
  txt[is.na(x)] <- NA_character_
  ifelse(!is.na(x) & x < 0.001, "<0.001", txt)
}
an_tab <- function(p) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}
an_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("emmeans")
}

test_that("in a study: the ARD program runs, the table from its ARD", {
  skip_on_cran()
  an_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "advs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "ANC-1")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(tfl_output("T-9-3", "table", label = "ANCOVA of the change", template = c(list(name = "ancova"), an_args)), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9-3.yml"))
  st <- tfl_read_study_spec(d)
  expect_message(ard <- tfl_build_ard(st, output_id = "T-9-3", dir = d, save = FALSE),
                 "ancova: the reference arm is")
  expect_true(nrow(ard) > 0L)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-9-3.yml")), st)
  t <- an_tab(suppressMessages(tfl_content_run(ro, ard)))
  expect_true(nrow(t) > 0L)
  expect_true(any(t$label == "p-value"))
})

# ---- the reference is the first level (#722): Placebo = 1, Drug B = 2, Drug A = 3 ----
# (alphabetical order is Drug A, Drug B, Placebo, so the default shows the level order)
rf_arms <- c("Placebo", "Drug B", "Drug A")
rf_data <- function() {
  set.seed(722)
  n <- 60L
  d <- data.frame(USUBJID = sprintf("DMY-%03d", seq_len(n)),
                  TRT01A = rep(rf_arms, each = 20L), TRT01AN = rep(1:3, each = 20L),
                  BASE = stats::rnorm(n, 100, 10))
  d$CHG <- -0.1 * d$BASE + c(0, -3, -6)[d$TRT01AN] + stats::rnorm(n, 0, 4)
  # the data step's factor (order_levels()): the arm in the order of TRT01AN
  d$TRT01A <- factor(d$TRT01A, levels = rf_arms)
  d
}
# the analysis's own code on these data: the message, the rows before the post step
rf_run <- function(ref = NULL, adjust = "none", d = rf_data()) {
  a <- c(an_args, if (!is.null(ref)) list(ref = ref), list(adjust = adjust))
  x <- tfl_template_expand("ancova", a)
  msg <- character()
  k <- withCallingHandlers(eval(parse(text = x$ard$analyses[[3L]]$code), list(data = d)),
                           message = function(m) {
                             msg <<- c(msg, trimws(conditionMessage(m)))
                             invokeRestart("muffleMessage")
                           })
  one <- function(s) unlist(k$stat[k$stat_name == s])
  list(msg = msg, x = x, k = data.frame(
    contrast = unlist(k$variable_level[k$stat_name == "estimate"]),
    estimate = one("estimate"), se = one("std.error"), df = one("df"),
    conf.low = one("conf.low"), conf.high = one("conf.high"), p.value = one("p.value")))
}

test_that("reference: the default is the first level (Placebo), `ref` puts another arm first", {
  an_skip()
  d <- rf_data()
  for (ref in list(NULL, "Placebo", "Drug B")) {
    used <- ref %||% "Placebo"
    for (adj in c("none", "tukey")) {
      r <- rf_run(ref, adj)
      expect_identical(r$msg, paste("ancova: the reference arm is", used), info = paste(used, adj))
      # by hand: lm on the arm relevelled to the reference; each other arm minus it
      d2 <- d
      d2$TRT01A <- stats::relevel(d2$TRT01A, ref = used)
      fit <- stats::lm(CHG ~ TRT01A + BASE, data = d2)
      cf <- summary(fit)$coefficients
      others <- setdiff(rf_arms, used)
      expect_identical(r$k$contrast, paste(others, "-", used), info = paste(used, adj))
      for (arm in others) {
        i <- r$k$contrast == paste(arm, "-", used)
        e <- cf[paste0("TRT01A", arm), "Estimate"]
        se <- cf[paste0("TRT01A", arm), "Std. Error"]
        tt <- e / se
        q <- if (adj == "none") stats::qt(0.975, fit$df.residual) else
          stats::qtukey(0.95, 3, fit$df.residual) / sqrt(2)
        p <- if (adj == "none") 2 * stats::pt(-abs(tt), fit$df.residual) else
          stats::ptukey(sqrt(2) * abs(tt), 3, fit$df.residual, lower.tail = FALSE)
        info <- paste(used, adj, arm)
        expect_equal(r$k$estimate[i], e, info = info)
        expect_equal(r$k$se[i], se, info = info)
        expect_equal(r$k$conf.low[i], e - q * se, info = info)
        expect_equal(r$k$conf.high[i], e + q * se, info = info)
        expect_equal(r$k$p.value[i], p, info = info)
      }
    }
  }
  # the arm minus the reference, whatever the reference: Drug A - Placebo is
  # the negative of Placebo - Drug A
  a <- rf_run("Placebo")$k
  b <- rf_run("Drug A")$k
  expect_equal(a$estimate[a$contrast == "Drug A - Placebo"],
               -b$estimate[b$contrast == "Placebo - Drug A"])
})
