# The Kaplan-Meier interval's default transformation: one place, the
# `defaults` of the `km` and `km_diff` methods of the ARD methods catalog
# (log-log in the sample standard, SAS PROC LIFETEST's default; survfit's own
# default is log).  The ARD rows and the figures read it; a company's catalog
# says its own (plan 17.3, canon tfl_dev 1a48d5a).

km_row <- function(args = "y = \"survival::Surv(AVAL, 1 - CNSR)\", times = c(30, 90)") {
  list(method = "km", dataset = "ADTTE", population_id = "SAF",
       variables = "TRTA", args = args)
}
km_code <- function(row) paste(tfl_ard_code(exact_spec(row), save = FALSE), collapse = "\n")
km_catalog <- function(defaults, method = "km") {
  m <- tfl_ard_methods()
  m$defaults[m$method == method] <- defaults
  m
}

test_that("the sample standard's KM methods default to log-log", {
  m <- tfl_ard_methods()
  expect_identical(m$defaults[m$method %in% c("km", "km_diff")],
                   rep("method.args = list(conf.type = \"log-log\")", 2L))
  expect_identical(.km_conf_type_default(), "log-log")
  # the notes say it, and how it differs from survfit's own
  for (k in c("km", "km_diff")) {
    expect_match(m$note[m$method == k], "log-log", fixed = TRUE)
    expect_match(m$note[m$method == k], "SAS PROC LIFETEST", fixed = TRUE)
    expect_match(m$note[m$method == k], "survfit's own", fixed = TRUE)
  }
  # and the model-args catalog stays true to survival: survfit's own default
  d <- .ard_catalog_csv("model_args.csv")
  expect_identical(d$default[d$fn == "survival::survfit" & d$arg == "conf.type"], "log")
})

test_that("the helper reads the km method's conf.type from the catalog in use", {
  expect_identical(.km_conf_type_default(km_catalog("method.args = list(conf.type = \"plain\")")), "plain")
  # a nested list with more than one argument
  expect_identical(.km_conf_type_default(km_catalog(
    "method.args = list(conf.int = 0.9, conf.type = \"log\")")), "log")
  # none: no default, no conf.type, not a call, another method's
  expect_null(.km_conf_type_default(km_catalog("")))
  expect_null(.km_conf_type_default(km_catalog("method.args = list(conf.int = 0.9)")))
  expect_null(.km_conf_type_default(km_catalog("method.args = my_args")))
  expect_null(.km_conf_type_default(km_catalog("method.args = list(")))
  # (another method's default is not the km's)
  m <- km_catalog("")
  m$defaults[m$method == "km_diff"] <- "method.args = list(conf.type = \"plain\")"
  expect_null(.km_conf_type_default(m))
  expect_null(.km_conf_type_default(tfl_ard_methods()[tfl_ard_methods()$method != "km", ]))
  # a catalog without the column
  expect_null(.km_conf_type_default(km_catalog("")[c("method", "call")]))
  # the one in use: the option
  withr::local_options(tflspec.ard_methods = km_catalog("method.args = list(conf.type = \"plain\")"))
  expect_identical(.km_conf_type_default(), "plain")
})

test_that("a km row without its own method.args gets the default; its own replaces it whole", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  code <- km_code(km_row())
  expect_match(code, "method.args = list(conf.type = \"log-log\")", fixed = TRUE)
  # the function's name is the same method
  f <- km_row()
  f$method <- "cardx::ard_survival_survfit"
  expect_match(km_code(f), "method.args = list(conf.type = \"log-log\")", fixed = TRUE)
  # a row's method.args replaces the default's, not merged into it
  own <- km_code(km_row(paste0("y = \"survival::Surv(AVAL, 1 - CNSR)\", times = 60, ",
                               "method.args = list(conf.int = 0.9)")))
  expect_match(own, "method.args = list(conf.int = 0.9)", fixed = TRUE)
  expect_false(grepl("log-log", own, fixed = TRUE))
  own <- km_code(km_row(paste0("y = \"survival::Surv(AVAL, 1 - CNSR)\", times = 60, ",
                               "method.args = list(conf.type = \"plain\")")))
  expect_match(own, "conf.type = \"plain\"", fixed = TRUE)
  expect_false(grepl("log-log", own, fixed = TRUE))
  # once, not twice
  expect_identical(lengths(regmatches(own, gregexpr("method.args", own, fixed = TRUE))), 1L)
})

test_that("a model written in x is the author's own R call: nothing is added", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  d <- list(method = "km_diff", dataset = "ADTTE", population_id = "SAF",
            args = paste("x = survival::survfit(survival::Surv(AVAL, 1 - CNSR) ~ TRTA,",
                         "data = data), times = c(30, 90)"))
  expect_false(grepl("method.args|log-log", km_code(d)))
  k <- km_row("x = survival::survfit(survival::Surv(AVAL, 1 - CNSR) ~ TRTA, data = data), times = 60")
  expect_false(grepl("method.args|log-log", km_code(k)))
})

test_that("a company's catalog says its own default; the defaults are read as call arguments", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  # a nested list with more than one argument keeps its commas
  withr::local_options(tflspec.ard_methods = km_catalog(
    "method.args = list(conf.type = \"plain\", conf.int = 0.9)"))
  expect_match(km_code(km_row()), "method.args = list(conf.type = \"plain\", conf.int = 0.9)", fixed = TRUE)
  # another default beside it, and a quoted comma
  withr::local_options(tflspec.ard_methods = km_catalog(
    "type = \"surv, x\", method.args = list(conf.type = \"plain\")"))
  code <- km_code(km_row())
  expect_match(code, "type = \"surv, x\"", fixed = TRUE)
  expect_match(code, "method.args = list(conf.type = \"plain\")", fixed = TRUE)
  # none: nothing added
  withr::local_options(tflspec.ard_methods = km_catalog(""))
  expect_false(grepl("method.args", km_code(km_row()), fixed = TRUE))
})

test_that("the default reaches the ARD: the log-log interval of a KM estimate", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE))
  row <- km_row("y = \"survival::Surv(AVAL, 1 - CNSR)\", times = c(30, 60)")
  fit <- function(ct) {
    f <- survival::survfit(survival::Surv(AVAL, 1 - CNSR) ~ TRTA, data = adam$ADTTE, conf.type = ct)
    summary(f, times = 60)$lower
  }
  low <- function() {
    built <- suppressMessages(suppressWarnings(
      tfl_build_ard(exact_spec(row), dir = dir, save = FALSE)))
    at60 <- vapply(built$variable_level, function(v) isTRUE(v == 60), NA)
    unname(unlist(built$stat[built$stat_name == "conf.low" & at60]))
  }
  expect_equal(sort(low()), sort(unname(fit("log-log"))), tolerance = 1e-8)
  expect_false(isTRUE(all.equal(sort(low()), sort(unname(fit("log"))))))
  # a company's "log" is survfit's own
  withr::local_options(tflspec.ard_methods = km_catalog("method.args = list(conf.type = \"log\")"))
  expect_equal(sort(low()), sort(unname(fit("log"))), tolerance = 1e-8)
})

test_that("the figures read the same place when their own conf type is not given", {
  km_steps <- function(...) {
    d <- tfl_fig_template("km_simple", data = "ADTTE", param = "OS", pop = "SAFFL", group = "TRT01A")
    paste(as.character(tfl_fig_design_code(d, "F-1", setup = TRUE, save = FALSE, name = "plot")),
          collapse = "\n")
  }
  # the sample standard
  expect_match(km_steps(), "conf.type = \"log-log\"", fixed = TRUE)
  # km_simple's model item
  model <- function() .fig_content_table()$km_curves$model$call
  expect_match(model(), "data = adtte_sub, conf.type = \"log-log\")", fixed = TRUE)
  # a company's: its own; the pieces are not kept from the sample standard's
  withr::local_options(tflspec.ard_methods = km_catalog("method.args = list(conf.type = \"plain\")"))
  expect_match(km_steps(), "conf.type = \"plain\"", fixed = TRUE)
  expect_false(grepl("log-log", km_steps(), fixed = TRUE))
  expect_match(model(), "conf.type = \"plain\"", fixed = TRUE)
  # survfit's own default is not written; none says survfit's own
  withr::local_options(tflspec.ard_methods = km_catalog("method.args = list(conf.type = \"log\")"))
  expect_false(grepl("conf.type", km_steps(), fixed = TRUE))
  expect_false(grepl("conf.type", model(), fixed = TRUE))
  withr::local_options(tflspec.ard_methods = km_catalog(""))
  expect_false(grepl("conf.type", model(), fixed = TRUE))
})

test_that("tfl_tpl km: conf_type given is the given; not given is the catalog's default", {
  fit_code <- function(...) {
    e <- tfl_template_expand("km", list(param = "PFS", by = "TRT01A", ...))
    st <- Filter(function(s) identical(s$step, "survfit"), e$data$steps)[[1L]]
    paste(.fig_stats_code(list(st), src = "df")$code, collapse = "\n")
  }
  expect_match(fit_code(), "survfit2(Surv(AVAL, CNSR == 0) ~ TRT01A, data = df, conf.type = \"log-log\")", fixed = TRUE)
  expect_match(fit_code(conf_type = "plain"), "conf.type = \"plain\"", fixed = TRUE)
  expect_false(grepl("conf.type", fit_code(conf_type = "log"), fixed = TRUE))
  expect_match(fit_code(conf_type = "log-log"), "conf.type = \"log-log\"", fixed = TRUE)
  withr::local_options(tflspec.ard_methods = km_catalog("method.args = list(conf.type = \"plain\")"))
  expect_match(fit_code(), "conf.type = \"plain\"", fixed = TRUE)
  expect_match(fit_code(conf_type = "log-log"), "conf.type = \"log-log\"", fixed = TRUE)
  withr::local_options(tflspec.ard_methods = km_catalog(""))
  expect_false(grepl("conf.type", fit_code(), fixed = TRUE))
})
