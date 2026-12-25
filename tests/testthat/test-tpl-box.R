# tflspec_v1/f_box: the distribution of a value over an ordered x, a
# box a group; the box (quartiles, mean, N) from the ARD, the whiskers and
# the outliers from the subjects' records; the N table under the x axis
# (canon 12-11).  The package's sample data (fictional) only; the study:
# helper-tpl-bds.R.
# Spec: tfl_dev spec/tflspec/03-series-tflspec-v1.md 3-26.

bx_report <- function(id, tpl) {
  c(paste0("id: ", id), "kind: figure", "label: Vital signs, box plot",
    "template:", "  name: tflspec_v1/f_box", tpl)
}

bx_tpl <- c("  population: SAF", "  from: ADVS", "  param: SYSBP", "  by: TRT01A", "  value: AVAL")

bx_resolve <- function(tpl) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(bx_report("F-1", tpl), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

bx_code <- function(tpl) paste(tfl_content_code(bx_resolve(tpl)), collapse = "\n")

test_that("SR0989 SR0991 SR0992 SR0993 SR0994 SR0997 SR0998 f_box's boxes read the ARD; its whiskers and outliers the records", {
  o <- bx_resolve(bx_tpl)
  r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_identical(as.character(r$rec_sub$where), "PARAMCD == \"SYSBP\"")
  a <- o$ard$analyses[[1L]]
  expect_identical(a$id, "BOX")
  code <- bx_code(bx_tpl)
  expect_match(code, paste0("ard_stats(ard, \"SYSBP\", variable = \"AVAL\", ",
                            "stats = c(\"N\", \"mean\", \"p25\", \"median\", \"p75\"), ",
                            "by = c(\"TRT01A\", \"AVISIT\"))"), fixed = TRUE)
  # the quartiles are not computed in the figure
  expect_false(grepl("quantile(", code, fixed = TRUE))
  expect_false(grepl("median(", code, fixed = TRUE))
  expect_false(grepl("mean(", code, fixed = TRUE))
  expect_match(code, "geom_boxplot(", fixed = TRUE)
  expect_match(code, "stat = \"identity\"", fixed = TRUE)
  expect_match(code, "p75 + 1.5 * (p75 - p25)", fixed = TRUE)
  expect_match(code, "aes(y = outlier)", fixed = TRUE)
  expect_match(code, "aes(y = mean)", fixed = TRUE)
  expect_match(code, "factor(AVISIT, levels = unique(AVISIT))", fixed = TRUE)
  expect_match(code, "position_dodge(width = 0.75)", fixed = TRUE)
  expect_match(code, "width = 0.6", fixed = TRUE)
  expect_match(code, "y = \"AVAL\"", fixed = TRUE)
  expect_match(code, "wrap_plots(p_box, p_n", fixed = TRUE)
  expect_false(grepl("scale_y_log10", code, fixed = TRUE))
  # SR0998: the N table is the ARD's N of each group at each x, written as the text under the axis
  flat <- gsub("\\s+", " ", gsub("\\(\\s+", "(", code))
  expect_match(flat, paste0("p_n_plot <- ggplot(data = ard_stats(ard, \"SYSBP\", variable = \"AVAL\", ",
                            "stats = \"N\", by = c(\"TRT01A\", \"AVISIT\")), mapping = aes(x = factor(AVISIT, ",
                            "levels = unique(AVISIT)), y = factor(TRT01A, levels = rev(unique(TRT01A))), label = N"), fixed = TRUE)
  expect_match(flat, "geom_text(size = tfl_num(\"text_size\"))", fixed = TRUE)
})

test_that("SR0994 SR0995 SR0998 f_box's options: log y, no N table, a continuous x, whiskers to the range, no points", {
  code <- bx_code(c(bx_tpl, "  log_y: true", "  n_table: false", "  x: ATPTN", "  x_type: continuous",
                    "  whiskers: range", "  mean_point: false", "  y_label: Systolic BP"))
  expect_match(code, "scale_y_log10()", fixed = TRUE)
  expect_false(grepl("p_n|geom_text", code))
  expect_match(code, "as.numeric(ATPTN)", fixed = TRUE)
  expect_match(code, ".outlier = FALSE", fixed = TRUE)
  expect_false(grepl("geom_point", code, fixed = TRUE))
  expect_match(code, "y = \"Systolic BP\"", fixed = TRUE)
  # tukey whiskers, the outliers not drawn
  code <- bx_code(c(bx_tpl, "  outliers: false"))
  expect_false(grepl("aes(y = outlier)", code, fixed = TRUE))
  expect_match(code, "aes(y = mean)", fixed = TRUE)
})

test_that("SR0990 f_box: population, from, param, by and value are required (canon 12-11)", {
  for (p in c("population", "from", "param", "by", "value")) {
    tpl <- bx_tpl[!startsWith(bx_tpl, paste0("  ", p, ":"))]
    expect_error(bx_resolve(tpl), p, info = p)
  }
})

test_that("SR0996 f_box's params it shares with f_trend are defined alike (canon 12-11)", {
  tr <- tfl_arg_defs(template = "tflspec_v1/f_trend")
  bx <- tfl_arg_defs(template = "tflspec_v1/f_box")
  shared <- c("population", "where", "subject_where", "from", "param", "by", "x", "param_var",
              "formats", "x_type", "log_y", "colours", "x_label", "legend_position", "legend_title",
              "n_table", "n_title", "n_height")
  # (value and y_label say what they mean in a box plot, dodge's default
  # is a box's; a description (help_en) may name the figure's marks)
  cols <- setdiff(names(bx), c("description", "help_en"))
  for (p in shared) {
    expect_identical(bx[bx$name == p, cols], tr[tr$name == p, cols], info = p, ignore_attr = TRUE)
  }
  expect_true(all(shared %in% bx$name))
})

# The box of each group and visit counted in plain R from the sample data:
# the quartiles as cards has them (type 2), the whiskers and the outliers
# by Tukey's rule
bx_direct <- function(param, var, one_arm = FALSE) {
  sl <- tflspec::adsl
  sl <- sl[sl$SAFFL %in% "Y" & !is.na(sl$TRT01A), c("USUBJID", "TRT01A")]
  if (one_arm) sl <- sl[sl$TRT01A %in% "Drug X", ]
  sl$TRT01A <- as.character(sl$TRT01A)
  vs <- bds_advs()
  vs <- vs[vs$PARAMCD == param & !is.na(vs[[var]]), c("USUBJID", "AVISIT", var)]
  x <- merge(vs, sl, by = "USUBJID")
  x$v <- x[[var]]
  x$AVISIT <- as.character(x$AVISIT)
  keys <- unique(x[c("TRT01A", "AVISIT")])
  out <- lapply(seq_len(nrow(keys)), function(i) {
    v <- x$v[x$TRT01A == keys$TRT01A[i] & x$AVISIT == keys$AVISIT[i]]
    q <- unname(stats::quantile(v, c(0.25, 0.5, 0.75), type = 2))
    far <- v < q[1L] - 1.5 * (q[3L] - q[1L]) | v > q[3L] + 1.5 * (q[3L] - q[1L])
    data.frame(TRT01A = keys$TRT01A[i], AVISIT = keys$AVISIT[i], N = length(v),
               p25 = q[1L], median = q[2L], p75 = q[3L],
               whisker_low = min(v[!far]), whisker_high = max(v[!far]), n_out = sum(far))
  })
  out <- do.call(rbind, out)
  out[order(out$TRT01A, out$AVISIT), ]
}

test_that("f_box on two arms and on one: its boxes, whiskers and outliers as plain R's, its RTF", {
  bds_skip()
  skip_if_not_installed("patchwork")
  for (one in c(FALSE, TRUE)) {
    d <- bds_study(withr::local_tempdir(), one_arm = one)
    r <- bds_run(d, "F-1", bx_report("F-1", bx_tpl))
    expect_identical(unique(r$ard$analysis_id), "SYSBP")
    expect_true(file.exists(r$rtf), info = one)
    want <- bx_direct("SYSBP", "AVAL", one_arm = one)
    got <- bds_helpers()$ard_stats(r$ard, "SYSBP", variable = "AVAL", stats = c("N", "p25", "median", "p75"),
                                   by = c("TRT01A", "AVISIT"))
    got <- got[order(as.character(got$TRT01A), as.character(got$AVISIT)), ]
    expect_identical(as.integer(got$N), want$N, info = one)
    expect_equal(got$p25, want$p25, info = one)
    expect_equal(got$median, want$median, info = one)
    expect_equal(got$p75, want$p75, info = one)
    # the figure's boxes: the content run on the ARD
    # (bds_run() left the report's code SPEC in its file)
    o <- tfl_read_output(file.path(d, "spec", "outputs", "F-1.yml"))
    st <- tfl_read_study_spec(d)
    p <- tfl_content_run(tfl_resolve_output(o, st), list(ard = r$ard), study = st)
    expect_s3_class(p, "patchwork")
    box <- p[[1L]]
    # the groups in the analysis set's order, as every figure of the study
    if (!one) expect_identical(levels(box$data$TRT01A), c("Drug X", "Control"))
    b <- as.data.frame(box$layers[[1L]]$layer_data(box$data))
    b <- b[order(as.character(b$TRT01A), as.character(b$AVISIT)), ]
    expect_equal(b$whisker_low, want$whisker_low, info = one)
    expect_equal(b$whisker_high, want$whisker_high, info = one)
    expect_identical(sum(!is.na(box$data$outlier)), sum(want$n_out), info = one)
  }
})

test_that("SR1244 SR1252: f_box takes f_trend's axes, lines, shapes and legend; its titles the variables' labels", {
  code <- bx_code(c(bx_tpl, "  y_max: 200", "  y_breaks: [100, 200]", "  ref_y: [140]", "  x_angle: 90", "  legend_n: true",
                    "  shapes: {Drug X: triangle, Control: square}"))
  expect_match(code, "coord_cartesian(ylim = c(NA, 200))", fixed = TRUE)
  expect_match(code, "scale_y_continuous(breaks = c(100, 200))", fixed = TRUE)
  expect_match(code, "geom_hline\\(\\s*yintercept = 140")
  expect_match(code, "angle = 90", fixed = TRUE)
  expect_match(code, "tfl_legend_n(ard, \"TRT01A\")", fixed = TRUE)
  expect_match(code, "aes(y = outlier, shape = TRT01A)", fixed = TRUE)
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(bx_report("F-1", bx_tpl), f)
  o <- tfl_template_resolve(.series_read_yaml(f), study = structure(list(), variable_labels = c(AVAL = "Analysis Value")))
  expect_match(paste(tfl_content_code(o), collapse = "\n"), "y = \"Analysis Value\"", fixed = TRUE)
})

test_that("SR1245: whiskers p5_p95 end at the ARD's percentiles, the records beyond are outliers", {
  tpl <- c(bx_tpl, "  whiskers: p5_p95")
  expect_true(all(c("p5", "p95") %in% .split_bar(paste(bx_resolve(tpl)$ard$analyses[[1L]]$statistics, collapse = " | "))))
  expect_false("p5" %in% .split_bar(paste(bx_resolve(bx_tpl)$ard$analyses[[1L]]$statistics, collapse = " | ")))
  code <- bx_code(tpl)
  expect_match(code, "AVAL < p5 | AVAL > p95", fixed = TRUE)
  expect_match(code, "whisker_low = p5", fixed = TRUE)
  bds_skip()
  skip_if_not_installed("patchwork")
  r <- bds_run(bds_study(withr::local_tempdir()), "F-1", bx_report("F-1", tpl))
  expect_true(file.exists(r$rtf))
})

test_that("SR1246: points draws every record, and no outlier twice", {
  code <- bx_code(c(bx_tpl, "  points: true"))
  expect_match(code, "position_jitterdodge(", fixed = TRUE)
  expect_false(grepl("y = outlier", code, fixed = TRUE))
  expect_false(grepl("jitterdodge", bx_code(bx_tpl), fixed = TRUE))
})
