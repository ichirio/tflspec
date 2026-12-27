# The figures show the report's code lists' labels (SR1322, tflspec#1341):
# the groups in the legend and the number at risk, the x axis's values, the
# subgroups' levels, in the lists' order, as the tables do.  The data, the
# models and the ARD keep the codes.  Fictional data, the arms coded A
# (Drug X) and P (Control), P first in the list.

# (the figures are drawn with no device open: a null one keeps them off
# Rplots.pdf)
grDevices::pdf(NULL)
withr::defer(grDevices::dev.off(), testthat::teardown_env())

test_that("SR1324 tfl_code_labels() gives each code its label, a value with none its code", {
  f <- tfl_code_labels("TRT01A", c(P = "Control", A = "Drug X"))
  expect_identical(f(c("A", "P", "X")), c("Drug X", "Control", "X"))
  expect_identical(f(factor(c("P", "A"))), c("Control", "Drug X"))
  # (the program's cl_<variable>, by its name)
  e <- new.env()
  assign("cl_trt01a", c(A = "Drug X"), envir = e)
  expect_identical(tfl_code_labels("TRT01A", env = e)(c("A", "P")), c("Drug X", "P"))
  # (no list, or a list of codes only: the values as they are)
  expect_identical(tfl_code_labels("SEX", env = e)(c("F", "M")), c("F", "M"))
  expect_identical(tfl_code_labels("SEX", c("F", "M"))(c("F", "M")), c("F", "M"))
})

test_that("SR1325 tfl_legend_n() writes the label with the code's N", {
  skip_if_not_installed("cards")
  ard <- cards::ard_tabulate(data.frame(TRT01A = c("A", "A", "P")), variables = "TRT01A")
  ard$analysis_id <- "BIGN"
  f <- tfl_legend_n(ard, "TRT01A", codelist = c(P = "Control", A = "Drug X"))
  expect_identical(f(c("P", "A")), c("Control (N=1)", "Drug X (N=2)"))
})

# One study for the template tests: the ARD built once, each report's figure
# made from its program's content (cached: the ARDs take a while)
fcl_cache <- new.env()
fcl_codelists <- c("codelists:", "  TRT01A: [{value: P, label: Control}, {value: A, label: Drug X}]",
                   "  SEX: [{value: M, label: Male}, {value: F, label: Female}]")
fcl_reports <- list(
  km = paste("template: {name: tflspec_v1/f_km, population: ITT, param: OS, by: TRT01A,",
             "risktable: true, summary_stats: [n, median, hr], ref_group: P}"),
  km_n = "template: {name: tflspec_v1/f_km, population: ITT, param: OS, by: TRT01A, legend_n: true}",
  km_fn = "template: {name: tflspec_v1/f_km_fn, population: ITT, param: OS, by: TRT01A}",
  box = "template: {name: tflspec_v1/f_box, population: SAF, from: ADLB, param: ALT, by: TRT01A, value: AVAL}",
  trend = "template: {name: tflspec_v1/f_trend, population: SAF, from: ADLB, param: ALT, by: TRT01A, value: CHG}",
  forest = c("template:", "  name: tflspec_v1/f_forest_hr", "  ref_group: P", "  population: ITT", "  param: OS",
             "  subgroup_vars: [SEX]", "  by: TRT01A", "  n_by_arm: [A, P]", "  conditions:",
             "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}",
             "    - {subgroup: SEX, subgroup_lvl: M, where: !r SEX == \"M\"}"))

fcl_study <- function() {
  if (!is.null(fcl_cache$st)) return(fcl_cache)
  d <- tempfile("fcl")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  # (the arms recoded: Control P, the other arm A)
  code <- function(x) {
    x <- as.data.frame(x)
    for (v in intersect(c("TRT01A", "TRT01P"), names(x))) {
      a <- as.character(x[[v]])
      x[[v]] <- ifelse(is.na(a), NA_character_, ifelse(a == "Control", "P", "A"))
    }
    x
  }
  dat <- list()
  for (nm in c("adsl", "adtte", "adlb")) {
    e <- new.env()
    utils::data(list = nm, package = "tflspec", envir = e)
    dat[[nm]] <- code(e[[nm]])
    stopifnot(setequal(stats::na.omit(unique(dat[[nm]]$TRT01A)), c("A", "P")))
    haven::write_xpt(dat[[nm]], file.path(d, "adam", paste0(nm, ".xpt")))
  }
  invisible(.test_study_init(d, adam = "adam", study_id = "FCL"))
  invisible(suppressMessages(copy_series_templates(d, series = "tflspec_v1")))
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (k in names(fcl_reports)) {
    writeLines(c(paste0("id: F-", k), "kind: figure", paste("label:", k), fcl_reports[[k]], fcl_codelists),
               file.path(out, paste0("F-", k, ".yml")))
  }
  fcl_cache$dir <- d
  fcl_cache$st <- tfl_read_study_spec(d)
  fcl_cache$data <- dat
  fcl_cache
}

# (the ARD build's lines on the console, its messages and warnings: not shown)
fcl_quiet <- function(x) {
  out <- NULL
  utils::capture.output(out <- suppressWarnings(suppressMessages(x)))
  out
}

# a report's figure (its content code, and the figure made)
fcl_figure <- function(k) {
  s <- fcl_study()
  id <- paste0("F-", k)
  if (!is.null(s[[id]])) return(s[[id]])
  ro <- suppressWarnings(tfl_resolve_output(tfl_read_outputs(s$dir)[[id]], s$st))
  ard <- local({
    w <- setwd(s$dir)
    on.exit(setwd(w))
    fcl_quiet(tfl_build_ard(s$st, output_id = id))
  })
  code <- suppressWarnings(tfl_content_code(ro, study = s$st))
  p <- suppressWarnings(suppressMessages(tfl_content_run(ro, c(s$data, list(ard = ard)), study = s$st)))
  s[[id]] <- list(code = paste(code, collapse = "\n"), plot = p)
  s[[id]]
}

fcl_skip <- function() {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "ggsurvfit", "patchwork")) skip_if_not_installed(p)
}

# a built plot's scale labels (in the scale's order)
fcl_labels <- function(p, aes) {
  # (a figure with a summary table below is a stack of parts: the legend's labels are read from the drawing)
  if (inherits(p, "patchwork") && identical(aes, "colour")) return(kc_drawn_colours(p)$labels)
  as.character(ggplot2::ggplot_build(p)$plot$scales$get_scales(aes)$get_labels())
}

test_that("f_km: the legend, the summary and the number at risk show the labels, in the list's order", {
  fcl_skip()
  f <- fcl_figure("km")
  # (the program shows the helper; the data keep the codes)
  expect_match(f$code, 'labels = tfl_code_labels("TRT01A")', fixed = TRUE)
  expect_match(f$code, 'scale_y_discrete(labels = tfl_code_labels("TRT01A"))', fixed = TRUE)
  expect_match(f$code, 'group_labels = tfl_code_labels("TRT01A")', fixed = TRUE)
  expect_identical(fcl_labels(f$plot, "colour"), c("Control", "Drug X"))
  # (the number at risk's rows, drawn: its y axis's texts, from the bottom --
  # the list's first group on top)
  texts <- function(g) c(if (is.character(g$label)) g$label, unlist(lapply(c(g$children, g$grobs), texts)))
  t <- texts(patchwork::patchworkGrob(if (inherits(f$plot, "patchwork")) f$plot else ggsurvfit::ggsurvfit_build(f$plot)))
  t <- t[startsWith(names(t), "axis") & t %in% c("A", "P", "Control", "Drug X")]
  expect_identical(unname(t), c("Drug X", "Control"))
  # (the summary's rows: the groups and the hazard ratio's comparison)
  ard <- local({
    s <- fcl_study()
    w <- setwd(s$dir)
    on.exit(setwd(w))
    fcl_quiet(tfl_build_ard(s$st, output_id = "F-km"))
  })
  rows <- .kms_rows(ard, c("n", "hr"), list(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK"),
                    .kms_labels_for(0.95), group_labels = tfl_code_labels("TRT01A", c(P = "Control", A = "Drug X")))
  first <- vapply(rows, `[[`, "", 1L)
  expect_identical(first[2:3], c("Control", "Drug X"))
  expect_match(first[4], "Drug X vs Control", fixed = TRUE)
})

test_that("f_km with legend_n: the label with its N", {
  fcl_skip()
  f <- fcl_figure("km_n")
  expect_identical(fcl_labels(f$plot, "colour"), c("Control (N=78)", "Drug X (N=80)"))
})

test_that("f_km_fn: km_curves() is given the code lists; the legend shows the labels", {
  fcl_skip()
  f <- fcl_figure("km_fn")
  expect_match(f$code, 'TRT01A = c(P = "Control", A = "Drug X")', fixed = TRUE)
  expect_identical(fcl_labels(f$plot, "colour"), c("Control (N=78)", "Drug X (N=80)"))
})

test_that("f_box and f_trend: the legend and the N table show the labels, in the list's order", {
  fcl_skip()
  for (k in c("box", "trend")) {
    f <- fcl_figure(k)
    expect_match(f$code, 'scale_x_discrete(labels = tfl_code_labels("AVISIT"))', fixed = TRUE, info = k)
    expect_identical(fcl_labels(f$plot[[1L]], "colour"), c("Control", "Drug X"), info = k)
    # (the N table: the first group on top)
    n_plot <- f$plot[[2L]]
    expect_identical(as.character(ggplot2::ggplot_build(n_plot)$layout$panel_params[[1L]]$y$get_labels()),
                     c("Drug X", "Control"), info = k)
  }
})

test_that("f_forest_hr: the subgroup's levels and the arms' columns show the labels, in the list's order", {
  fcl_skip()
  f <- fcl_figure("forest")
  expect_match(f$code, 'SEX = c(M = "Male", F = "Female")', fixed = TRUE)
  y <- ggplot2::ggplot_build(f$plot)$layout$panel_params[[1L]]$y$get_labels()
  y <- trimws(as.character(y))
  expect_true(all(c("Male", "Female") %in% y))
  expect_lt(match("Male", y), match("Female", y))
  expect_false(any(c("M", "F") %in% y))
})
