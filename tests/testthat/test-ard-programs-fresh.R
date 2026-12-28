# Each template's ARD program runs by what it attaches itself (cards, dplyr): in
# an R of its own, with no tflspec attached and no ARD made before.  A figure
# has the items that make an ARD beside its model: a call its own R writes
# without a package (`survfit2(...)`, which only a figure program's setup
# attaches) is written with it.

test_that("every template's ARD program runs in a fresh R, with no ARD there before", {
  skip_on_cran()
  for (p in c("cards", "cardx", "dplyr", "haven", "ggsurvfit", "survival")) skip_if_not_installed(p)
  d <- ep_study(withr::local_tempdir())
  more <- function(id, lines) {
    f <- file.path(d, "spec", "outputs", paste0("X-", id, ".yml"))
    cat(lines, sep = "\n", file = f, append = TRUE)
  }
  for (id in c("f_km", "f_box", "f_trend", "f_rate_plot", "f_scatter_ref")) more(id, "  legend_n: true")
  more("f_km", c("  ref_group: Control", "  summary_stats: [n, events, median_ci, hr, hr_ci, pvalue]",
                 # (an ARD item that reads the curves' model: its program makes the model, too)
                 "analysis:", "  - {id: MED, method: custom, data: adtte_sub, code: !r 'cardx::ard_survival_survfit(km_fit, probs = 0.5)'}"))
  st <- tfl_read_study_spec(d)
  kinds <- vapply(tfl_read_outputs(d), function(o) as.character(o$kind), "")
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  withr::local_dir(d)
  ran <- character()
  for (id in paste0("X-", names(ep_reports))) {
    # (the samples of series functions: the study's setup file has those, or no ARD is made)
    if (kinds[[id]] == "listing" || startsWith(id, "X-sample_")) next
    code <- tfl_ard_code(st, output_id = id, save = FALSE, dir = d)
    writeLines(c(code, "saveRDS(ard, 'made.rds')"), "prog.R")
    unlink("made.rds")
    out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--no-init-file", "prog.R"), stdout = TRUE, stderr = TRUE))
    expect_true(file.exists("made.rds"), info = paste(c(id, utils::tail(out, 6L)), collapse = "\n"))
    ran <- c(ran, id)
    if (id == "X-f_km") {
      expect_true(any(grepl("ggsurvfit::survfit2(", code, fixed = TRUE)))
      a <- suppressWarnings(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
      expect_true("MED" %in% a$analysis_id)
    }
  }
  expect_true(all(paste0("X-", c("f_km", "f_km_fn", "f_forest_hr", "f_box", "f_trend", "f_rate_plot", "f_scatter_ref", "t_survival")) %in% ran))
})

test_that("a call is written with its package only where nothing gives it", {
  q <- function(code, ...) .qualify_ns(code, ...)
  expect_identical(q("fit <- survfit2(Surv(AVAL, CNSR == 0) ~ TRT01A, data = d)"),
                   "fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d)")
  same <- c("x <- filter(d, AGE > 1)", "y <- stats::lm(a ~ b)\nz <- quantile(1)", "f <- function(survfit2) survfit2(1)",
            "x <- d$survfit2(1)", "x <- set_levels(d)", "# survfit2(1)", "x <- 'survfit2(1)'", "x <- not_a_function_of_any(1)")
  expect_identical(q(same), same)
  # (the study's own function of that name; its file cannot be read)
  expect_identical(q("survfit2(1)", own = "survfit2 <- function(x) x"), "survfit2(1)")
  expect_identical(q("survfit2(1)", own = NULL), "survfit2(1)")
})
