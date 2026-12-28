# tflspec_v1/f_scatter_ref: one point a subject, x against y, coloured by
# group, with reference lines, an identity line, labels of the four areas,
# panels, log axes and equal axes.  The package's sample data (fictional)
# only; the numbers are counted by hand from small data frames.
# Spec: tfl_dev spec/tflspec/03-series-tflspec-v1.md 3-27.

sr_resolve <- function(extra = character(), base = c("  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL")) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: F-1", "kind: figure", "label: Baseline against post-baseline", "template:",
               "  name: tflspec_v1/f_scatter_ref", base, extra), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

sr_code <- function(extra = character(), ...) paste(tfl_content_code(sr_resolve(extra, ...)), collapse = "\n")

# six subjects, two groups; S5 has no y, S6 a y of 0
sr_data <- data.frame(USUBJID = paste0("S", 1:6), ARM = c("B", "A", "A", "B", "A", "B"),
                      X = c(1, 2, 3, 4, 5, 6), Y = c(2, 3, NA, 5, 6, 0))

test_that("SR1022 SR1023 SR1030 SR1031: points by group; from, by, x and y are required; the safety set", {
  code <- sr_code()
  expect_match(code, "geom_point(", fixed = TRUE)
  expect_match(code, "aes(x = BASE, y = AVAL, colour = TRT01A)", fixed = TRUE)
  for (p in c("from", "by", "x", "y")) {
    base <- c("  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL")
    expect_error(sr_resolve(base = base[!startsWith(base, paste0("  ", p, ":"))]), p, info = p)
  }
  o <- sr_resolve()
  expect_identical(attr(o, "args")$population, "SAF")
})

test_that("SR1024 SR1025 SR1029: adsl_sub and rec_sub, the where only; no analysis, no ARD", {
  o <- sr_resolve("  where: !r 'PARAMCD == \"ALT\"'")
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(names(r), c("adsl_sub", "rec_sub"))
  expect_identical(as.character(r$rec_sub$where), "PARAMCD == \"ALT\"")
  expect_length(o$ard$analyses, 0L)
  code <- sr_code()
  for (f in c("max(", "min(", "tail(", "last(")) expect_false(grepl(f, code, fixed = TRUE), info = f)
})

test_that("SR1026 SR1027 SR1028: more than one record a subject is an error naming the first subject", {
  d <- rbind(sr_data, sr_data[c(3, 2), ])
  expect_error(tfl_scatter_points(d, "X", "Y"), "2 subjects have more than one.*the first is S2.*`where`")
  # one subject in two panels is one record in each
  d <- rbind(cbind(sr_data, P = "ALT"), cbind(sr_data, P = "AST"))
  expect_no_error(suppressMessages(tfl_scatter_points(d, "X", "Y", facet = "P")))
  d <- rbind(d, d[2L, ])
  expect_error(tfl_scatter_points(d, "X", "Y", facet = "P"), "in each P.*1 subject has more than one.*first is S2")
})

test_that("SR1032 SR1040: a subject with no value, or 0 or less on a log axis, is counted and left out", {
  expect_message(p <- tfl_scatter_points(sr_data, "X", "Y"), "1 subject left out.*no value of X or Y")
  expect_identical(p$USUBJID, c("S1", "S2", "S4", "S5", "S6"))
  m <- testthat::capture_messages(p <- tfl_scatter_points(sr_data, "X", "Y", log_y = TRUE))
  expect_match(m, "1 subject left out of the figure: no value", all = FALSE)
  expect_match(m, "1 subject left out of the figure: a value of 0 or less on a log axis (Y)", fixed = TRUE, all = FALSE)
  expect_identical(p$USUBJID, c("S1", "S2", "S4", "S5"))
})

test_that("SR1033 SR1034 SR1035: the reference lines in the figure style's look; the identity line", {
  code <- sr_code(c("  ref_x: [1, 3]", "  ref_y: [2]", "  identity_line: true"))
  expect_match(code, "geom_vline(\n    xintercept = c(1, 3),", fixed = TRUE)
  expect_match(code, "geom_hline(\n    yintercept = 2,", fixed = TRUE)
  expect_match(code, "linetype = tfl_setting(\"ref_linetype\")", fixed = TRUE)
  expect_match(code, "geom_abline(\n    slope = 1,", fixed = TRUE)
  expect_false(grepl("geom_abline|geom_vline|geom_hline", sr_code()))
})

test_that("SR1036 SR1037: the texts of the four areas; one ref_x and one ref_y are needed", {
  code <- sr_code(c("  ref_x: [1]", "  ref_y: [2]", "  quadrant_labels: {top_left: High, bottom_right: Low}"))
  expect_match(code, "label = \"High\"", fixed = TRUE)
  expect_match(code, "label = \"Low\"", fixed = TRUE)
  expect_equal(lengths(regmatches(code, gregexpr("annotate(", code, fixed = TRUE))), 2L)
  for (e in list("  ref_y: [2]", c("  ref_x: [1, 2]", "  ref_y: [2]"), c("  ref_x: [1]"))) {
    expect_error(sr_resolve(c("  quadrant_labels: {top_left: High}", e)), "one ref_x and one ref_y")
  }
})

test_that("SR1038 SR1039 SR1041: panels, log axes, equal axes", {
  code <- sr_code(c("  facet: PARAMCD", "  facet_ncol: 2", "  log_x: true", "  log_y: true", "  equal_axes: true"))
  # (the strips say PARAM's text, SR1549)
  expect_match(code, paste0("facet_wrap[(]\\s*facets = ggplot2::vars[(]PARAMCD[)],\\s*ncol = 2,\\s*",
                            "labeller = ggplot2::labeller[(]PARAMCD = tfl_code_labels[(]\"PARAMCD\", param_labels[(]rec_sub"))
  expect_match(code, "scale_x_log10()", fixed = TRUE)
  expect_match(code, "scale_y_log10()", fixed = TRUE)
  expect_match(code, "coord_fixed(", fixed = TRUE)
  expect_match(sr_code(c("  x_min: 0", "  y_max: 100")), "coord_cartesian(xlim = c(0, NA), ylim = c(NA, 100))", fixed = TRUE)
  plain <- sr_code()
  expect_false(grepl("facet_wrap|log10|coord_fixed|coord_cartesian", plain))
})

test_that("SR1042: the groups are in the code list's order", {
  cl_arm <- c(A = "Drug A", B = "Drug B")
  p <- suppressMessages(tfl_scatter_points(sr_data, "X", "Y", by = "ARM"))
  expect_identical(levels(p$ARM), c("A", "B"))
  # no list: the order of the data
  rm(cl_arm)
  expect_identical(levels(suppressMessages(tfl_scatter_points(sr_data, "X", "Y", by = "ARM"))$ARM), c("B", "A"))
  d <- sr_data[order(sr_data$ARM), ]
  expect_identical(levels(suppressMessages(tfl_scatter_points(d, "X", "Y", by = "ARM"))$ARM), c("A", "B"))
})

test_that("SR1043 SR1044 SR1247: axis titles wrap; shared arguments are f_box's; the common arguments exist", {
  code <- sr_code(c("  x_label: one two three four", "  axis_title_width: 10"))
  expect_match(code, "x = \"one two\\nthree four\"", fixed = TRUE)
  sc <- tfl_arg_defs(template = "tflspec_v1/f_scatter_ref")
  bx <- tfl_arg_defs(template = "tflspec_v1/f_box")
  for (a in c("subject_where", "log_y", "x_label", "colours", "shapes", "legend_position", "legend_title",
              "legend_n", "x_breaks", "y_breaks", "y_min", "y_max", "axis_title_width")) {
    s <- sc[sc$name == a, ]
    b <- bx[bx$name == a, ]
    for (k in intersect(setdiff(names(s), c("default", "help_en", "help_ja", "description")), names(b))) {
      expect_identical(s[[k]], b[[k]], info = paste(a, k))
    }
  }
  expect_true(all(c("x_min", "x_max", "y_min", "y_max", "legend_n") %in% sc$name))
})

test_that("SR1022 SR1032 SR1040: the written program runs; the points drawn and the subjects left out are the subjects with a record", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adlb"), "SC-1")
  saf <- data$adsl$USUBJID[data$adsl$SAFFL == "Y"]
  lb <- data$adlb[data$adlb$USUBJID %in% saf & data$adlb$AVISIT == "CYCLE 2 DAY 1", ]
  st <- NULL
  run <- function(id, lines) {
    f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
    writeLines(c(paste0("id: ", id), "kind: figure", "label: Baseline against cycle 2", "template:",
                 "  name: tflspec_v1/f_scatter_ref", "  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL", lines), f)
    st <<- tfl_read_study_spec(d)
    ro <- tfl_resolve_output(tfl_read_output(f), st)
    msg <- testthat::capture_messages(p <- tfl_content_run(ro, data, study = st))
    # the written program (the report's own run) makes the figure's file
    suppressMessages(tfl_run_output(id, dir = d))
    expect_true(file.exists(file.path(d, "output", "tfl", paste0(id, ".rtf"))))
    list(points = ggplot2::ggplot_build(p)$data[[1L]], msg = msg)
  }
  left <- function(msg) sum(as.numeric(sub(" subjects? left out.*$", "", grep("left out", msg, value = TRUE))))
  # one panel: the safety set's subjects with an ALT at cycle 2 (a value of 0 or less on a log axis is left out)
  alt <- lb[lb$PARAMCD == "ALT", ]
  r <- run("F-SC-1", c("  where: !r 'PARAMCD == \"ALT\" & AVISIT == \"CYCLE 2 DAY 1\"'", "  log_x: true", "  log_y: true"))
  expect_equal(nrow(r$points) + left(r$msg), nrow(alt))
  ok <- !is.na(alt$BASE) & !is.na(alt$AVAL) & alt$BASE > 0 & alt$AVAL > 0
  expect_equal(nrow(r$points), sum(ok))
  expect_equal(sort(as.vector(table(r$points$colour))), sort(as.vector(table(alt$TRT01A[ok]))))
  # two panels: a subject in each
  two <- lb[lb$PARAMCD %in% c("ALT", "AST"), ]
  r <- run("F-SC-2", c("  where: !r 'PARAMCD %in% c(\"ALT\", \"AST\") & AVISIT == \"CYCLE 2 DAY 1\"'", "  facet: PARAMCD"))
  expect_equal(nrow(r$points) + left(r$msg), nrow(two))
})

test_that("SR1022 SR1042 f_scatter_ref: groups coded A and B with labels in the report's code list: the legend shows the labels in the list's order, B before A", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adlb"), "SC-L", recode = tplfig_arm_recode)
  expect_true(all(c("A", "B") %in% data$adsl$TRT01A))
  f <- file.path(d, "spec", "outputs", "F-SC-L.yml")
  writeLines(c("id: F-SC-L", "kind: figure", "label: Baseline against cycle 2", "template:",
               "  name: tflspec_v1/f_scatter_ref", "  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL",
               "  where: !r 'PARAMCD == \"ALT\" & AVISIT == \"CYCLE 2 DAY 1\"'", tplfig_arm_codelist()), f)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  p <- suppressMessages(tfl_content_run(ro, data, study = st))
  g <- tplfig_arm_labels(p)
  expect_identical(g$codes, c("B", "A"))
  expect_identical(g$labels, c("Control", "Drug X"))
  # the points of each group are the safety set's subjects with a value, by hand from the labels' data
  saf <- tflspec::adsl$USUBJID[tflspec::adsl$SAFFL == "Y"]
  lb <- tflspec::adlb[tflspec::adlb$USUBJID %in% saf & tflspec::adlb$PARAMCD == "ALT" &
                        tflspec::adlb$AVISIT == "CYCLE 2 DAY 1" & !is.na(tflspec::adlb$BASE) & !is.na(tflspec::adlb$AVAL), ]
  expect_identical(tabulate(ggplot2::ggplot_build(p)$data[[1L]]$group, 2L),
                   c(sum(lb$TRT01A == "Control"), sum(lb$TRT01A == "Drug X")))
})

# one report of f_scatter_ref on the labelled groups, the arguments given as `lines`
tsr_labelled <- function(lines, id = "F-SC-K") {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  data <- tplfig_study(d, c("adsl", "adlb"), "SC-K", recode = tplfig_arm_recode)
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: figure", "label: Baseline against cycle 2", "template:",
               "  name: tflspec_v1/f_scatter_ref", "  from: ADLB", "  by: TRT01A", "  x: BASE", "  y: AVAL",
               "  where: !r 'PARAMCD == \"ALT\" & AVISIT == \"CYCLE 2 DAY 1\"'", lines, tplfig_arm_codelist()), f)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  suppressMessages(tfl_content_run(ro, data, study = st))
}

test_that("SR1410 f_scatter_ref: colours keyed by the groups' labels go to the groups; a key that is none stops and names the groups", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  b <- ggplot2::ggplot_build(tsr_labelled(tplfig_arm_colours("label")))$data[[1L]]
  expect_identical(unique(b$colour[b$group == 1L]), "#0000FF")
  expect_identical(unique(b$colour[b$group == 2L]), "#FF0000")
  expect_error(tsr_labelled("  colours: {Drug Q: red}"),
               "`colours` names \"Drug Q\": the groups of TRT01A are .*B \\(Control\\)")
})

test_that("SR1410 f_scatter_ref: shapes keyed by the groups' labels go to the groups; a key that is none stops and names the groups", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  by_label <- ggplot2::ggplot_build(tsr_labelled(tplfig_arm_shapes("label")))$data[[1L]]
  by_code <- ggplot2::ggplot_build(tsr_labelled(tplfig_arm_shapes("code")))$data[[1L]]
  expect_identical(by_label$shape, by_code$shape)
  expect_identical(length(unique(by_label$shape)), 2L)
  expect_error(tsr_labelled("  shapes: {Drug Q: square}"), "`shapes` names \"Drug Q\": the groups of TRT01A are")
})

test_that("SR1038: facet_ncol is a whole number of 1 or more, point_size 0 or more, point_alpha 0 to 1", {
  sc <- tfl_arg_defs(template = "tflspec_v1/f_scatter_ref")
  a <- function(n) sc[sc$name == n, ]
  expect_identical(a("facet_ncol")$type, "integer")
  expect_identical(c(a("facet_ncol")$min, a("point_size")$min, a("point_alpha")$min, a("point_alpha")$max), c(1, 0, 0, 1))
  expect_no_error(sr_resolve(c("  facet: PARAMCD", "  facet_ncol: 2", "  point_size: 3", "  point_alpha: 0.5")))
  expect_error(sr_resolve(c("  facet: PARAMCD", "  facet_ncol: 0")), "facet_ncol")
  # (the type check of a value: where an argument's value is judged by its type)
  expect_match(.arg_type_problem(1.5, "integer", "facet_ncol"), "whole number")
  expect_null(.arg_type_problem(2, "integer", "facet_ncol"))
  expect_error(sr_resolve("  point_size: -1"), "point_size")
  expect_error(sr_resolve("  point_alpha: 1.5"), "point_alpha")
})

test_that("SR1408: the common arguments of a figure of lines or intervals are not f_scatter_ref's", {
  sc <- tfl_arg_defs(template = "tflspec_v1/f_scatter_ref")
  expect_false(any(c("linetypes", "conf_level", "formats") %in% sc$name))
  expect_false(any(grepl("_cell$", sc$name)))
})
