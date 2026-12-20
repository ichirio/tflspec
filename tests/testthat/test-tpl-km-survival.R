# tflspec's adtte: ggsurvfit's, attached by an earlier test, has no TRT01A
# (under devtools::test() the helpers' copy is behind it)
adtte <- tflspec::adtte

km_skip <- function() {
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("dplyr")
}

test_that("the B file in the figure designer: the report's own items seen, saved the same", {
  skip_on_cran()
  km_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), "KM-2")
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(system.file("extdata", "template-spec", "F-14-2-3.yml", package = "tflspec"))
  fb <- file.path(d, "spec", "outputs", "F-14-2-3.yml")
  tfl_write_output(tfl_template_to_spec(o, st), fb)
  # the report file keeps the own items' syntax
  b <- tfl_read_output(fb)
  expect_identical(vapply(b$content, `[[`, "", "fn"),
                   c("km_curve", "censor_mark", "geom_hline", rep("tfl_ard_number", 3L), "labs"))
  # the designer's design of it (the sheets bridge), written and read as
  # the designer keeps it (spec/figures/<id>.yml)
  fd <- tfl_sheets_from_yaml(d, templates = "expand")$figures[["F-14-2-3"]]
  design <- do.call(tfl_fig_design, fd[intersect(names(fd), names(formals(tfl_fig_design)))])
  kinds <- vapply(design$layers, `[[`, "", "layer")
  expect_identical(kinds, c("km_curve", "censor_mark", "call", rep("ard_number", 3L)))
  expect_identical(design$layers[[3L]]$fn, "geom_hline")
  expect_identical(design$layers[[3L]]$args$yintercept, 0.5)
  expect_identical(design$layers[[4L]]$label, "Median (days), Drug X: {value}")
  expect_identical(design$layers[[6L]]$analysis_id, "HR")
  expect_identical(design$plot$add[[1L]], list(fn = "labs", args = list(y = "Probability of No Skin Disorder")))
  expect_identical(design$plot$x_label, "Time (Days)")
  f1 <- tempfile(fileext = ".yml")
  f2 <- tempfile(fileext = ".yml")
  on.exit(unlink(c(f1, f2)), add = TRUE)
  tfl_write_fig_design(design, f1)
  back <- tfl_read_fig_design(f1)
  tfl_write_fig_design(back, f2)
  expect_identical(readLines(f2), readLines(f1))
  expect_identical(unclass(back), unclass(design))
  # the design read back writes the report's figure (the one writer of a
  # report's figure from a design: a part of the program, no head)
  expect_identical(as.character(tflspec:::.fig_design_content_code(back, "F-14-2-3")),
                   tflspec:::.content_fig_code(tfl_resolve_output(b, st)))
  # the same design as a script of its own carries the study helpers it calls
  own <- tfl_fig_design_code(back, plot_id = "F-14-2-3", save = FALSE, name = "content")
  expect_true(any(grepl("^if [(]!exists[(]\"order_levels\"[)][)] ", own)))
})

test_that("km takes the report's plot.x_by / x_max for its axis, its arguments first", {
  km_skip()
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(d)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"),
                       full.names = TRUE), d, recursive = TRUE)
  s <- tfl_read_study_spec(d)
  km <- function(args, plot) {
    o <- tfl_output("F-9", "figure",
                    data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                             list(step = "param", value = "PFS"))),
                    template = c(list(name = "km"), do.call(km_survival_args, c(list(by = "TRT01A"), args))))
    o$plot <- plot
    x <- tfl_template_to_spec(o, s)
    unlist(lapply(x$data$steps, function(st) if (identical(st$step, "code")) st$code))
  }
  expect_true("x_breaks <- seq(0, 30, by = 6)" %in% km(list(), list(x_by = 6, x_max = 30)))
  # (no x_max: to the first break at or after the last time)
  expect_true("x_breaks <- seq(0, ceiling(max(fit$time) / 6 - 1e-8) * 6, by = 6)" %in% km(list(), list(x_by = 6)))
  expect_true("x_breaks <- seq(0, ceiling(max(fit$time) / 3 - 1e-8) * 3, by = 3)" %in%
                km(list(x_step = 3), list(x_by = 6)))
  expect_true("x_breaks <- pretty(c(0, max(fit$time)))" %in% km(list(), list(x_label = "Months")))
})
