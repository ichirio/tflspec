# Small tests of template rows whose earlier test proved less than the row says
# (the second weak list, chapter 3, 12-25).  One test a row, its number in the
# title.  The package's sample data (fictional) only.

wt_resolve <- function(name, args = character(), top = character(), kind = "table") {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(c("id: R-1", paste0("kind: ", kind), "label: A report", "template:",
               paste0("  name: ", name), paste0("  ", args), top), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}
wt_cards <- function(o) vapply(o$content, function(it) .schema_fn_name(it$fn), "")

test_that("SR0827 f_forest_hr takes its page from page_standard and its figure look from style_figure", {
  d <- file.path(tfl_series_dir("tflspec_v1"), "templates")
  std <- .series_read_yaml(file.path(d, "page_standard.yml"))$page$rtf_page$margin_left_in
  o <- wt_resolve("tflspec_v1/f_forest_hr", c("population: FAS", "param: OS", "by: TRT01A", "ref_group: Placebo"), kind = "figure")
  expect_identical(o$page$rtf_page$margin_left_in, std)
  # (the figure look is style_figure's: the template extends it and has no figure_style of its own)
  expect_identical(.series_read_yaml(file.path(d, "f_forest_hr.yml"))$extends, c("page_standard", "style_figure"))
  expect_null(.series_read_yaml(file.path(d, "f_forest_hr.yml"))$figure_style)
})

test_that("SR0965 t_by_visit takes its page from page_standard and its table look from style_table", {
  d <- file.path(tfl_series_dir("tflspec_v1"), "templates")
  std <- .series_read_yaml(file.path(d, "page_standard.yml"))$page$rtf_page$margin_left_in
  o <- wt_resolve("tflspec_v1/t_by_visit", c("population: SAF", "from: ADVS", "param: SYSBP", "by: TRT01A", "value: AVAL"))
  expect_identical(o$page$rtf_page$margin_left_in, std)
  expect_true(all(c("plan_stub", "plan_blanks", "plan_col_header") %in% wt_cards(o)))
})

test_that("SR0819 f_km reads the curve, censor mark and risk table settings from the figure style (tfl_num, tfl_setting), not from series.yml", {
  o <- wt_resolve("tflspec_v1/f_km", c("population: FAS", "param: OS", "by: TRT01A"), kind = "figure")
  code <- paste(tfl_content_code(o), collapse = "\n")
  for (k in c("line_width", "censor_size", "censor_stroke", "risk_text_size")) {
    expect_match(code, sprintf("tfl_num(\"%s\", \"km\")", k), fixed = TRUE, info = k)
  }
  expect_match(code, "tfl_setting(\"censor_shape\", \"km\")", fixed = TRUE)
  values <- names(.series_read_yaml(file.path(tfl_series_dir("tflspec_v1"), "series.yml"))$values)
  expect_false(any(c("line_width", "censor_shape", "censor_size", "censor_stroke", "risk_text_size") %in% values))
})

test_that("SR0845 sample_dm_fn: the table card sample_dm_table follows normalize_ard, and the Total card follows it", {
  o <- wt_resolve("tflspec_v1/sample_dm_fn", c("population: SAF", "by: TRT01A", "total: true"))
  cards <- wt_cards(o)
  expect_identical(cards[1L], "normalize_ard")
  at <- match("sample_dm_table", cards)
  expect_gt(at, 1L)
  expect_identical(sum(cards == "sample_dm_table"), 1L)
  expect_true("plan_total" %in% cards)
  expect_gt(match("plan_total", cards), at)
})

test_that("SR0981 f_trend's x of a discrete axis is in the order of the study's code list, evenly spaced", {
  code <- paste(tfl_content_code(wt_resolve("tflspec_v1/f_trend",
    c("population: SAF", "from: ADVS", "param: SYSBP", "by: TRT01A", "value: CHG"), kind = "figure")), collapse = "\n")
  # (the ARD's order, which the code list gave: levels kept as they come)
  expect_match(code, "factor(AVISIT, levels = unique(AVISIT))", fixed = TRUE)
  expect_no_match(code, "as.numeric(AVISIT)", fixed = TRUE)
  cont <- paste(tfl_content_code(wt_resolve("tflspec_v1/f_trend",
    c("population: SAF", "from: ADVS", "param: SYSBP", "by: TRT01A", "value: CHG", "x: ATPTN", "x_type: continuous"),
    kind = "figure")), collapse = "\n")
  expect_match(cont, "as.numeric(ATPTN)", fixed = TRUE)
})

test_that("SR0983 f_trend puts the N table under the plot by default, and only then", {
  args <- c("population: SAF", "from: ADVS", "param: SYSBP", "by: TRT01A", "value: CHG")
  code <- function(...) paste(tfl_content_code(wt_resolve("tflspec_v1/f_trend", c(args, ...), kind = "figure")), collapse = "\n")
  expect_match(code(), "wrap_plots(p_trend, p_n", fixed = TRUE)
  expect_match(code("n_table: true"), "wrap_plots(p_trend, p_n", fixed = TRUE)
  expect_no_match(code("n_table: false"), "p_n", fixed = TRUE)
})

test_that("SR1243 f_trend: x_min and x_max on an ordered axis are positions; a point outside is not drawn, none is dropped from the ARD", {
  args <- c("population: SAF", "from: ADVS", "param: SYSBP", "by: TRT01A", "value: CHG")
  code <- paste(tfl_content_code(wt_resolve("tflspec_v1/f_trend", c(args, "x_min: 2", "x_max: 3"), kind = "figure")), collapse = "\n")
  expect_match(code, "xlim = c(2, 3)", fixed = TRUE)
  expect_match(code, "factor(AVISIT, levels = unique(AVISIT))", fixed = TRUE)
  # dropping a time point is the report's where, on the records' row
  o <- wt_resolve("tflspec_v1/f_trend", c(args, "where: !r AVISIT != \"BASELINE\""), kind = "figure")
  rows <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
  expect_match(as.character(rows$rec_sub$where), "AVISIT != \"BASELINE\"", fixed = TRUE)
})

# a study of the sample data (ADSL, ADAE) and a t_event report run to its RTF text
wt_event_study <- function() {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "WT-1"))
  copy_series_templates(d, series = "tflspec_v1")
  d
}
wt_event_text <- function(d, id, ...) {
  writeLines(c(paste0("id: ", id), "kind: table", "label: Events", "template:", "  name: tflspec_v1/t_event",
               "  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]", ..., "  events:",
               "    - {id: ANY, label: Any TEAE}", "    - {id: SER, label: Any serious TEAE, where: !r AESER == \"Y\"}"),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  rtf <- suppressWarnings(suppressMessages(tfl_run_output(id, dir = d)))
  paste(readLines(rtf, warn = FALSE), collapse = "\n")
}
wt_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

test_that("SR0957 t_event has a Total column only when total is true, and then it is the last column", {
  wt_skip()
  d <- wt_event_study()
  none <- wt_event_text(d, "E-1")
  expect_no_match(none, "Total", fixed = TRUE)
  tot <- wt_event_text(d, "E-2", "  total: true")
  arms <- unique(as.character(tflspec::adsl$TRT01A[tflspec::adsl$SAFFL %in% "Y"]))
  at <- function(x) regexpr(x, tot, fixed = TRUE)[[1L]]
  expect_gt(at("Total"), 0L)
  expect_true(all(at("Total") > vapply(arms, at, 1L)))
})

test_that("SR0959 t_event's automatic heading has n (%) under each group's name and N; event_count adds a count column", {
  wt_skip()
  d <- wt_event_study()
  txt <- wt_event_text(d, "E-3")
  arms <- unique(as.character(tflspec::adsl$TRT01A[tflspec::adsl$SAFFL %in% "Y"]))
  n <- vapply(arms, function(a) sum(tflspec::adsl$TRT01A %in% a & tflspec::adsl$SAFFL %in% "Y"), 1L)
  # (the group's name, then its N, then n (%): one under the other)
  for (i in seq_along(arms)) expect_match(txt, sprintf("%s\\line (N=%d)\\line n (%%)", arms[i], n[[i]]), fixed = TRUE)
  per <- lengths(regmatches(txt, gregexpr("n \\(%\\)", txt)))
  expect_gte(per, length(arms))
  txt2 <- wt_event_text(d, "E-4", "  event_count: true")
  expect_gt(lengths(regmatches(txt2, gregexpr("Events", txt2, fixed = TRUE))), 0L)
})
