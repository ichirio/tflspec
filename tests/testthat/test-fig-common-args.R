# SR1224 (1-15-10): every figure template has the common arguments, with
# defaults; one that does not fit the figure is left out, its reason in
# chapter 3 of the template spec.  The figure templates are found by what they
# extend (style_figure), so that a new one is covered.  Each template has its
# own definition of an argument (there is no shared place), so a copy that
# differs from the reference is named here.

fca_common <- c("x_label", "y_label", "x_breaks", "y_breaks", "x_min", "x_max", "y_min", "y_max",
                "axis_title_width", "legend_position", "legend_title", "legend_n",
                "colours", "shapes", "linetypes", "ref_x", "ref_y", "conf_level")

# the arguments a figure does not have, and why (chapter 3, the template's section)
fca_left_out <- list(
  f_km = character(),
  f_km_fn = c(conf_level = "draws no interval (f_km has conf_band)"),
  f_trend = character(),
  f_box = c(linetypes = "a box has no group lines", conf_level = "no interval: the whiskers are 1.5 IQR"),
  f_forest_hr = c(y_label = "the y axis is the rows", y_breaks = "the y axis is the rows",
                  y_min = "the y axis is the rows", y_max = "the y axis is the rows",
                  ref_y = "the y axis is the rows", legend_position = "no groups, no legend",
                  legend_title = "no groups, no legend", legend_n = "no groups, no legend",
                  colours = "no groups", shapes = "no groups", linetypes = "no groups"),
  # (f_rate_plot: two axes of its own, the percentage and the risk difference, and the rows for the y axis)
  f_rate_plot = c(x_label = "two x axes: rate_label and risk_diff_label", y_label = "the y axis is the rows",
                  x_breaks = "two x axes: rate_breaks and risk_diff_breaks",
                  y_breaks = "the y axis is the rows", x_min = "two x axes: risk_diff_min",
                  x_max = "two x axes: rate_max and risk_diff_max", y_min = "the y axis is the rows",
                  y_max = "the y axis is the rows", linetypes = "no group lines, one point a group",
                  ref_x = "the line is the zero of the risk difference", ref_y = "the y axis is the rows"),
  f_scatter_ref = c(linetypes = "points, no group lines", conf_level = "no interval"))

# the figure templates that are samples of another one (pending: SR1224 asks
# for the common arguments of every figure template; GT decides about these)
fca_pending <- c("sample_km_fn", "sample_km_hybrid")

# the figures that draw alike share the text: the time-to-event curves, and the
# estimate by x figures (a value at x, by group)
fca_families <- list(c("f_km", "f_km_fn"), c("f_trend", "f_box"))
# one exception to the same text, with its reason
fca_text_exempt <- c("f_km_fn:x_breaks" = "no number at risk to name",
                     "f_box:shapes" = "its points are the outliers and the records (an older text)")
# the argument whose text names the figure's own default: not compared
fca_text_own <- c("x_label", "y_label")

fca_templates <- function() {
  d <- file.path(tfl_series_dir("tflspec_v1"), "templates")
  nm <- sub("[.]yml$", "", list.files(d, pattern = "[.]yml$"))
  out <- list()
  for (n in nm) {
    t <- .series_read_yaml(file.path(d, paste0(n, ".yml")))
    if ("style_figure" %in% unlist(t$extends) && !identical(n, "style_figure")) out[[n]] <- t
  }
  out
}

fca_def <- function(t, a) {
  d <- t$params[[a]]
  d[setdiff(names(d), c("default", "ard_arg"))]
}

test_that("SR1224 SR1409: each figure template has the common arguments, or says why not (f_rate_plot: the ones it leaves out)", {
  ts <- fca_templates()
  expect_true(all(c("f_km", "f_km_fn", "f_trend", "f_box", "f_forest_hr") %in% names(ts)))
  for (n in setdiff(names(ts), fca_pending)) {
    expect_true(n %in% names(fca_left_out), info = paste(n, "has no left-out list: add it here and in chapter 3"))
    has <- intersect(fca_common, names(ts[[n]]$params))
    out <- names(fca_left_out[[n]])
    expect_setequal(c(has, out), fca_common)
    expect_length(intersect(has, out), 0L)
  }
})

test_that("SR1224: a common argument is defined alike in the figures that draw alike", {
  ts <- fca_templates()
  # every figure is in a family or the only one of its kind
  for (n in setdiff(names(ts), fca_pending)) {
    if (!n %in% unlist(fca_families)) expect_true(n %in% c("f_forest_hr", "f_rate_plot", "f_scatter_ref"), info = paste(n, "is in no family"))
  }
  for (fam in fca_families) {
    for (a in fca_common) {
      defs <- lapply(fam[fam %in% names(ts) & vapply(fam, function(n) a %in% names(ts[[n]]$params), NA)],
                     function(n) fca_def(ts[[n]], a))
      names(defs) <- fam[fam %in% names(ts) & vapply(fam, function(n) a %in% names(ts[[n]]$params), NA)]
      if (length(defs) < 2L) next
      ref <- defs[[1L]]
      for (n in names(defs)[-1L]) {
        d <- defs[[n]]
        keys <- c("type", "input", "choices", "tier", "step")
        for (k in keys) {
          expect_identical(d[[k]], ref[[k]], info = sprintf("%s: %s of %s differs from %s's", a, k, n, names(defs)[1L]))
        }
        if (paste0(n, ":", a) %in% names(fca_text_exempt) || a %in% fca_text_own) next
        for (k in c("label", "description", "help")) {
          expect_identical(d[[k]], ref[[k]], info = sprintf("%s: %s of %s differs from %s's", a, k, n, names(defs)[1L]))
        }
      }
    }
  }
})

# ---- each new argument, once, in a finished figure ---------------------------------

fca_code <- function(tpl, args, fig = TRUE) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-1", "kind: figure", "label: A figure", "template:", paste0("  name: tflspec_v1/", tpl),
               args), f)
  paste(tfl_content_code(tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))),
        collapse = "\n")
}

test_that("SR1224: f_km_fn passes the common arguments to km_curves(); the old legend stops", {
  base <- c("  population: ITT", "  param: OS", "  by: TRT01A")
  code <- fca_code("f_km_fn", c(base, "  x_min: 2", "  x_max: 24", "  x_breaks: [2, 12, 24]", "  y_max: 0.9",
                                "  legend_position: right", "  legend_title: Arm", "  legend_n: false",
                                "  ref_x: [12]", "  ref_y: [0.5]"))
  expect_match(code, "legend_position = \"right\"", fixed = TRUE)
  expect_match(code, "legend_title = \"Arm\"", fixed = TRUE)
  expect_match(code, "legend_n = FALSE", fixed = TRUE)
  expect_match(code, "ref_x = 12", fixed = TRUE)
  expect_match(code, "x_min = 2", fixed = TRUE)
  # nothing set: the call has none of them (the figure as before)
  plain <- fca_code("f_km_fn", base)
  expect_false(grepl("x_min|x_max|y_min|y_max|x_breaks|y_breaks|ref_x|ref_y|legend_title|colours|shapes|linetypes", plain))
  # (legend_n is true there: the legend of f_km_fn always showed the N)
  expect_match(plain, "legend_n = TRUE", fixed = TRUE)
  expect_error(fca_code("f_km_fn", c(base, "  legend: bottom")), "legend_position|legend")
})

test_that("SR1224: x_min and x_max of the by-x figures say what the values are on an axis of visits", {
  ts <- fca_templates()
  for (n in c("f_trend", "f_box")) {
    for (a in c("x_min", "x_max")) {
      expect_match(ts[[n]]$params[[a]]$description, "positions (1 = the first visit); whole numbers show those visits whole",
                   fixed = TRUE, info = paste(n, a))
    }
  }
})
