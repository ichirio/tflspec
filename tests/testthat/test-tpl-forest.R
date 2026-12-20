fr_skip <- function() {
  skip_if_not_installed("dplyr")
  skip_if_not_installed("patchwork")
  skip_if_not_installed("survival")
  skip_if_not_installed("cardx")
}

# ---- the reference is the first level (#722): Placebo = 1, Drug B = 2, Drug A = 3 ----
fr_arms <- c("Placebo", "Drug B", "Drug A")
fr_data <- function() {
  set.seed(7220)
  n <- 120L
  d <- data.frame(USUBJID = sprintf("DMY-%03d", seq_len(n)),
                  TRT01A = rep(fr_arms, each = n / 3L), TRT01AN = rep(1:3, each = n / 3L),
                  SEX = rep(c("F", "M"), length.out = n))
  d$AVAL <- stats::rexp(n, rate = c(0.10, 0.07, 0.05)[d$TRT01AN])
  d$CNSR <- stats::rbinom(n, 1L, 0.3)
  # the data step's factor (order_levels()): the arm in the order of TRT01AN
  d$TRT01A <- factor(d$TRT01A, levels = fr_arms)
  d
}
# the template's data step (derive) and its overall Cox analysis, run on the data
fr_hr <- function(ref = NULL) {
  x <- tfl_template_expand("forest_hr", c(list(param = "OS", population = "ITT", group = "TRT01A",
                                               subgroups = "SEX"),
                                          if (!is.null(ref)) list(ref = ref)))
  d <- fr_data()
  der <- x$ard$analysis_data[[1L]]$derive
  if (!is.null(der)) for (e in strsplit(as.character(unclass(der)), " | ", fixed = TRUE)[[1L]]) {
    d <- eval(parse(text = sprintf("dplyr::mutate(d, %s)", e)))
  }
  ard <- suppressWarnings(eval(parse(text = x$ard$analyses[[1L]]$code), list(data = d)))
  # the rows the figure's ard_stats() step gives: an estimate for every arm
  # (the reference's is 1), an interval for the others
  a <- ard[ard$stat_name %in% c("estimate", "conf.low", "conf.high"), ]
  arm <- vapply(a$variable_level, function(v) as.character(v[[1L]]), "")
  num <- function(s) {
    z <- a$stat[a$stat_name == s]
    stats::setNames(vapply(z, function(v) as.numeric(v[[1L]]), 0), arm[a$stat_name == s])
  }
  arms <- arm[a$stat_name == "estimate"]
  list(x = x, est = data.frame(
    TRT01A = arms, estimate = unname(num("estimate")),
    conf.low = unname(num("conf.low")[arms]), conf.high = unname(num("conf.high")[arms]),
    n_obs = 40L))
}

test_that("ref: the default reference is Placebo (the first level); ref = Drug B makes it Drug B", {
  fr_skip()
  d <- fr_data()
  for (ref in list(NULL, "Placebo", "Drug B")) {
    used <- ref %||% "Placebo"
    r <- fr_hr(ref)
    d2 <- d
    d2$TRT01A <- stats::relevel(d2$TRT01A, ref = used)
    fit <- survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ TRT01A, data = d2)
    hr <- exp(stats::coef(fit))
    names(hr) <- sub("^TRT01A", "", names(hr))
    others <- setdiff(fr_arms, used)
    expect_setequal(r$est$TRT01A, fr_arms)
    expect_true(is.na(r$est$conf.low[r$est$TRT01A == used]), info = used)
    expect_equal(stats::setNames(r$est$estimate, r$est$TRT01A)[others], hr[others],
                 tolerance = 1e-6, info = used)
    ci <- exp(stats::confint.default(fit))
    rownames(ci) <- sub("^TRT01A", "", rownames(ci))
    expect_equal(r$est$conf.low[match(others, r$est$TRT01A)], unname(ci[others, 1L]),
                 tolerance = 1e-6, info = used)
    expect_equal(r$est$conf.high[match(others, r$est$TRT01A)], unname(ci[others, 2L]),
                 tolerance = 1e-6, info = used)
  }
})

test_that("SR0837 forest_hr without by is an error naming the template and the argument", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-9", "kind: figure", "label: Forest",
               "template:", "  name: tflspec_v1/f_forest_hr", "  param: OS"), f)
  expect_error(tfl_template_resolve(.series_read_yaml(f), study = list(settings = list())),
               "tflspec_v1/f_forest_hr needs by", fixed = TRUE)
})
