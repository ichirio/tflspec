# A figure template in a study: the study made from XPT data, the report
# written as a template SPEC and read back, its three uses checked against
# each other (the template SPEC's design run, A: the program with the
# template's call, B: the written-out report read back), and the program
# of the design (no call) checked for tflspec functions.

tplfig_png <- function(p) {
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f))
  ggplot2::ggsave(f, p, width = 9, height = 5, dpi = 72)
  unname(tools::md5sum(f))
}

# a study of the package's datasets as XPT files (tflplanner::tfl_ai_study_init()); the
# datasets as the study reads them.  `series`: the series it copies (NULL:
# none yet, the caller copies the one it names).  `recode`: a function of a
# dataset's name and the dataset, for the one the study holds (the group
# variable's codes, say)
tplfig_study <- function(d, datasets, id = "FIG-1", series = "tflspec_v1", recode = NULL) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in datasets) {
    ds <- tflspec:::.ai_chr(getExportedValue("tflspec", x))
    if (!is.null(recode)) ds <- recode(x, ds)
    haven::write_xpt(ds, file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = id)
  if (length(series)) copy_series_templates(d, series = series)
  lapply(stats::setNames(nm = datasets), function(x)
    as.data.frame(haven::read_xpt(file.path(d, "adam", paste0(x, ".xpt")))))
}

# The report `o` (a template SPEC) in the study `d`: the figure of each use,
# expected the same; returns the A program, the resolved report and the PNG.
# (A report with an analysis set: each use makes its subjects from the
# study, as its program does -- canon 11-15)
tplfig_check <- function(o, d, data) {
  f <- file.path(d, "spec", "outputs", paste0(o$id, ".yml"))
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  png_t <- tplfig_png(suppressMessages(tfl_content_run(ro, data, study = st)))
  # A: the data steps written out, the call, the report's own items (the
  # subjects part first, its reads of the study's files: run in the study)
  a <- tfl_content_code(ro, study = st)
  call <- a[grepl("<- tflspec::tfl_tpl(", a, fixed = TRUE)]
  testthat::expect_true(any(grepl(sprintf(", \"%s\"", o$template$name), call, fixed = TRUE)))
  env <- new.env(parent = .fig_pkg_env(c(attr(a, "libs"), "tflspec")))
  for (n in names(data)) assign(n, data[[n]], envir = env)
  eval(parse(text = tfl_fig_setup_code()), env)
  eval(parse(text = tfl_helpers_code()), env)
  wd <- setwd(d)
  on.exit(setwd(wd), add = TRUE)
  eval(parse(text = a), env)
  setwd(wd)
  testthat::expect_identical(tplfig_png(env$content), png_t)
  # B: the written-out report, read back
  b <- tfl_template_to_spec(tfl_read_output(f), st)
  b$id <- paste0(o$id, "-B")
  fb <- file.path(d, "spec", "outputs", paste0(b$id, ".yml"))
  tfl_write_output(b, fb)
  rb <- tfl_resolve_output(tfl_read_output(fb), st)
  testthat::expect_null(attr(rb, "template"))
  testthat::expect_identical(tplfig_png(suppressMessages(tfl_content_run(rb, data, study = st))), png_t)
  # the program of the design (no call): no tflspec function in it
  code <- tfl_content_code(ro, template = "items")
  testthat::expect_false(any(grepl("tpl_", code, fixed = TRUE)))
  calls <- unique(all.names(parse(text = code), functions = TRUE))
  testthat::expect_length(intersect(calls, getNamespaceExports("tflspec")), 0L)
  list(a = a, ro = ro, png = png_t, b_file = fb)
}

# The group variable as a study has it: codes with labels.  The code list's
# order is B, A (then the others), neither the codes' nor the data's order:
# the labels by code, in the list's order.  The package's data hold the
# labels (Drug X, Control) as TRT01A; a study written with `recode =
# tplfig_arm_recode` holds the codes, and the report says the labels in
# `codelists:` (tplfig_arm_codelist()).
tplfig_arm_codes <- function() {
  arms <- unique(stats::na.omit(as.character(tflspec::adsl$TRT01A)))
  lab <- c("Control", "Drug X", setdiff(arms, c("Control", "Drug X")))
  stats::setNames(lab, c("B", "A", LETTERS[-(1:2)][seq_len(length(lab) - 2L)]))
}
tplfig_arm_recode <- function(x, ds) {
  if ("TRT01A" %in% names(ds)) {
    cd <- tplfig_arm_codes()
    ds$TRT01A <- unname(stats::setNames(names(cd), cd)[as.character(ds$TRT01A)])
  }
  ds
}
tplfig_arm_codelist <- function() {
  cd <- tplfig_arm_codes()
  c("codelists:", "  TRT01A:", paste0("    - {value: ", names(cd), ", label: ", cd, "}"))
}
# the groups of a scale and their printed labels, the two arms of the sample
# in the order they come
tplfig_arm_labels <- function(p) {
  sc <- ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")
  br <- sc$get_breaks()
  lb <- unname(sc$get_labels(br))
  list(codes = br[br %in% c("A", "B")], labels = lb[br %in% c("A", "B")])
}
# the colours of the groups, a line of the template's arguments: B blue, A red, the others green;
# `keys`: each group named by its "code" or by its "label" in the report's code list
tplfig_arm_colours <- function(keys = "code") {
  cd <- tplfig_arm_codes()
  col <- c("#0000FF", "#FF0000", rep("#00FF00", length(cd) - 2L))
  paste0("  colours: {", paste0("\"", if (keys == "label") unname(cd) else names(cd), "\": \"", col, "\"", collapse = ", "), "}")
}
# the shapes of the groups, the same way: B a triangle, A a square, the others a circle
tplfig_arm_shapes <- function(keys = "code") {
  cd <- tplfig_arm_codes()
  shp <- c("triangle", "square", rep("circle", length(cd) - 2L))
  paste0("  shapes: {", paste0("\"", if (keys == "label") unname(cd) else names(cd), "\": ", shp, collapse = ", "), "}")
}
