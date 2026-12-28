# The rows of chapter 3 of the spec (the templates of the series tflspec_v1)
# that no other test names: one short test a template, its SR numbers in the
# title.  The series files are read as they ship; a report is resolved with
# tfl_template_resolve() (no study, no data).  Rows of the comparisons, the
# column headers, f_km's summary table and p-values, f_forest_hr, f_rate_plot,
# f_scatter_ref and t_by_visit's blank rows are tested with their own branches.

v1_dir <- function() tfl_series_dir("tflspec_v1")
v1_tpl <- function(name) .series_read_yaml(file.path(v1_dir(), "templates", paste0(name, ".yml")))
v1_names <- function() sub("[.]yml$", "", list.files(file.path(v1_dir(), "templates"), "[.]yml$"))

# a report of a template: `args` the lines under `template:` after its name,
# `top` the report's own lines (data:, content: ...)
v1_resolve <- function(name, args = character(), top = character(), kind = "table") {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(c("id: R-1", paste0("kind: ", kind), "label: A report", "template:",
               paste0("  name: ", name), paste0("  ", args), top), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}
v1_rows <- function(o) stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
v1_an <- function(o) stats::setNames(o$ard$analyses, vapply(o$ard$analyses, `[[`, "", "id"))
v1_cards <- function(o) vapply(o$content, function(it) .schema_fn_name(it$fn), "")
# the arguments of a card, by its function and, when given, its id
v1_card <- function(o, fn, id = NULL) {
  hit <- which(v1_cards(o) == fn)
  if (!is.null(id)) hit <- hit[vapply(o$content[hit], function(it) identical(it$id, id), NA)]
  if (length(hit)) o$content[[hit[[1L]]]]$args
}
v1_params <- function(name) names(v1_tpl(name)$params)

test_that("SR0310 SR0311 SR0876 the series tflspec_v1 holds table, listing and figure templates in chain places", {
  sy <- .series_read_yaml(file.path(v1_dir(), "series.yml"))
  expect_identical(sy$name, "tflspec_v1")
  tn <- v1_names()
  expect_true(all(c("t_summary", "l_records", "f_km_fn") %in% tn))
  pages <- grep("^page_", tn, value = TRUE)
  looks <- grep("^style_", tn, value = TRUE)
  expect_setequal(c(pages, looks), c("page_standard", "page_small", "style_table", "style_figure"))
  for (n in c(pages, looks)) expect_null(v1_tpl(n)$extends, info = n)
  for (n in setdiff(tn, c(pages, looks))) {
    ext <- unlist(v1_tpl(n)$extends)
    expect_true(length(ext) > 0L && all(ext %in% tn), info = n)
  }
})

test_that("SR0675 SR0676 SR0679 SR0681 SR0324 series.yml: its keys, a description a value, the code lists", {
  sy <- .series_read_yaml(file.path(v1_dir(), "series.yml"))
  expect_setequal(names(sy), c("spec_version", "name", "package", "label", "released", "needs", "fixes",
                               "values", "descriptions", "codelists"))
  expect_identical(sy$package, "tflspecv1")
  expect_setequal(names(sy$descriptions), names(sy$values))
  for (d in sy$descriptions) expect_true(is.character(d) && length(d) == 1L && nzchar(d) && !grepl("\n", d))
  expect_setequal(names(sy$codelists), c("SEX", "AGEGR1", "RACE", "ETHNIC"))
  expect_identical(vapply(sy$codelists$SEX, `[[`, "", "value"), c("F", "M"))
})

test_that("SR0677 series.yml's values are the ones of the table", {
  v <- .series_read_yaml(file.path(v1_dir(), "series.yml"))$values
  expect_identical(v[c("population_safety", "population_efficacy", "population_pk")],
                   list(population_safety = "SAF", population_efficacy = "FAS", population_pk = "PK"))
  expect_identical(v$total, FALSE)
  expect_identical(c(v$total_label, v$missing_label), c("Total", "Missing"))
  expect_identical(v$count_cell, "{n} ({p:.1f%})")
  expect_identical(c(v$max_rows_t_summary, v$max_rows_t_hierarchy, v$max_rows_t_event, v$max_rows_l_records),
                   c(26L, 24L, 24L, 36L))
  expect_identical(v$conf_level, 0.95)
  expect_identical(c(v$time, v$censor, v$time_unit, v$conf_type), c("AVAL", "CNSR", "months", "log-log"))
})

test_that("SR0678 a template reads series values only in a `default: !series` and in style_table's cards", {
  for (n in setdiff(v1_names(), "style_table")) {
    ln <- readLines(file.path(v1_dir(), "templates", paste0(n, ".yml")), encoding = "UTF-8", warn = FALSE)
    ln <- ln[!grepl("^\\s*#", ln) & grepl("!series", ln, fixed = TRUE)]
    expect_true(all(grepl("^\\s*default: !series ", ln)), info = n)
  }
  st <- paste(readLines(file.path(v1_dir(), "templates", "style_table.yml"), warn = FALSE), collapse = "\n")
  expect_true(grepl("!series count_cell", st, fixed = TRUE))
})

test_that("SR0682 SR0683 SR0684 SR0686 SR0688 SR0689 SR0690 page_standard: Letter, the page only, tokens in the fixed lines", {
  p <- v1_tpl("page_standard")
  expect_null(p$extends)
  expect_true(!any(c("params", "data", "analysis", "content", "figure_style") %in% names(p)))
  expect_identical(p$page$rtf_page$paper_size, "letter")
  # every value written, rtfreporter's defaults too
  expect_identical(p$page$rtf_page[c("margin_top_in", "margin_left_in")], list(margin_top_in = 0.75, margin_left_in = 0.75))
  expect_identical(p$page$rtf_style$font, "Courier New")
  expect_identical(p$page$rtf_style$font_size_half_points, 18L)
  # the header's numbered lines are before the title (first), the footer's in last
  expect_identical(names(p$page$header$first), as.character(1:6))
  expect_identical(p$page$header$first[["1"]]$left, "{COMPANY}")
  expect_true(length(p$page$footer$last) > 0L)
  expect_match(p$page$footer$last[[1L]]$left, "{PROGRAM_FULL}", fixed = TRUE)
})

test_that("SR0694 SR0695 SR0696 page_small: its own page values, narrower margins and smaller text than page_standard", {
  s <- v1_tpl("page_small")
  b <- v1_tpl("page_standard")
  expect_null(s$extends)
  expect_true(!any(c("params", "data", "analysis", "content", "figure_style") %in% names(s)))
  expect_identical(s$page$rtf_page$paper_size, "letter")
  expect_lt(s$page$rtf_page$margin_left_in, b$page$rtf_page$margin_left_in)
  expect_lt(s$page$rtf_style$font_size_half_points, b$page$rtf_style$font_size_half_points)
  # every page value is written (it does not take page_standard's)
  expect_setequal(names(s$page), names(b$page))
  expect_setequal(names(s$page$rtf_page), names(b$page$rtf_page))
})

test_that("SR0700 SR0720 a report names a page style and a look, and takes the page of the first, the cards of the second", {
  o <- v1_resolve("[tflspec_v1/page_small, tflspec_v1/style_table]", top = c(
    "content:", "  - plan_cells: {categorical: '{n}'}"))
  expect_identical(o$page$rtf_page$margin_left_in, 0.5)
  expect_true(all(c("plan_stub", "plan_blanks", "plan_columns", "plan_col_header") %in% v1_cards(o)))
  o <- v1_resolve("[tflspec_v1/page_standard, tflspec_v1/style_table]", top = c(
    "content:", "  - plan_cells: {categorical: '{n}'}"))
  expect_identical(o$page$rtf_page$margin_left_in, 0.75)
})

test_that("SR0711 SR0712 SR0714 SR0715 style_table: the look's cards and values, no page, no extends, no arguments", {
  s <- v1_tpl("style_table")
  expect_null(s$extends)
  expect_null(s$page)
  expect_null(s$params)
  ids <- vapply(s$content, `[[`, "", "id")
  expect_identical(ids, c("cells", "stub", "blanks", "columns", "style", "header"))
  card <- function(id) s$content[[match(id, ids)]][[2L]]
  expect_identical(card("cells")$na, "-")
  expect_identical(card("stub")$name, "row_label")
  expect_true(all(unlist(card("blanks")[c("first", "last", "counted")])))
  expect_identical(card("columns")$widths[["row_label"]], 40L)
  expect_identical(card("columns")$widths[[".values"]], 18L)
  expect_true(card("style")$align_count_pct)
  txt <- vapply(card("header")$header, function(h) h$text %||% "", "")
  expect_true(all(c("Characteristic", "(N={n})") %in% txt))
})

test_that("SR0716 SR0718 a report's card of the same id replaces the look's; a study's copy of style_table changes the look", {
  o <- v1_resolve("[tflspec_v1/page_standard, tflspec_v1/style_table]", top = c(
    "content:", "  - id: columns", "    plan_columns: {widths: {row_label: 50, .values: 15}}"))
  w <- v1_card(o, "plan_columns", "columns")$widths
  expect_identical(c(w[["row_label"]], w[[".values"]]), c(50L, 15L))
  # the copy of the series in a study: its style_table, edited
  local_test_series(with = c("t_summary"))
  f <- file.path(getOption("tflspec.series_dir"), "tflspec_test", "templates", "style_table.yml")
  writeLines(sub("row_label: 40", "row_label: 55", readLines(f, warn = FALSE), fixed = TRUE), f)
  o <- v1_resolve("tflspec_test/t_summary", c("population: SAF", "by: TRT01A", "continuous: [AGE]"))
  expect_identical(v1_card(o, "plan_columns", "columns")$widths[["row_label"]], 55L)
})

test_that("SR0721 SR0722 SR0723 SR0724 SR0727 style_figure: the three tables of figure_style, no page, no extends, no arguments", {
  s <- v1_tpl("style_figure")
  expect_null(s$extends)
  expect_null(s$page)
  expect_null(s$params)
  expect_setequal(names(s$figure_style), c("settings", "colours", "markers"))
  st <- s$figure_style$settings
  expect_true(all(c("key", "value", "note") %in% unique(unlist(lapply(st, names)))))
  ty <- unique(unlist(lapply(st, `[[`, "type")))
  # (a row of one kind of figure carries its type; the file also has box, forest and trend rows)
  expect_true(all(c("km", "waterfall", "swimmer") %in% ty))
  expect_true(all(vapply(s$figure_style$colours, function(r) "colour" %in% names(r), NA)))
})

test_that("SR0729 a figure report names a page style and style_figure: the page of the first, the figure style of the second", {
  o <- v1_resolve("[tflspec_v1/page_standard, tflspec_v1/style_figure]", kind = "figure", top = c(
    "content:", "  - rtfplot: {render_dpi: 300}"))
  expect_identical(o$page$rtf_page$margin_left_in, 0.75)
})

test_that("SR0730 SR0731 SR0732 SR0733 SR0735 SR0736 SR0739 SR0741 SR0743 t_summary: its data, analysis, pages and filter", {
  expect_identical(unlist(v1_tpl("t_summary")$extends), c("page_standard", "style_table"))
  args <- c("population: SAF", "by: TRT01A", "continuous: [AGE]", "categorical: [SEX]")
  o <- v1_resolve("tflspec_v1/t_summary", c(args, "where: AGE >= 65"))
  expect_true(all(c("table_plan", "plan_cells") %in% v1_cards(o)))
  # the page is page_standard's, the table look style_table's
  expect_identical(o$page$rtf_page$margin_left_in, 0.75)
  expect_true(all(c("plan_stub", "plan_blanks", "plan_col_header") %in% v1_cards(o)))
  # data: the subjects of the set, and nothing else; where goes into its row
  rows <- v1_rows(o)
  expect_identical(names(rows), "adsl_sub")
  expect_identical(rows$adsl_sub$population, "SAF")
  expect_identical(as.character(rows$adsl_sub$where), "AGE >= 65")
  # analysis: the headings' N, a continuous and a categorical item, an id a variable
  an <- v1_an(o)
  expect_identical(names(an), c("BIGN", "AGE", "SEX"))
  expect_identical(c(an$AGE$method, an$SEX$method), c("continuous", "categorical"))
  expect_identical(as.character(unlist(an$SEX$statistics)), c("n", "N", "p"))
  expect_identical(names(v1_an(v1_resolve("tflspec_v1/t_summary", c(args, "analysis_ids: {AGE: A1}")))),
                   c("BIGN", "A1", "SEX"))
  # the pages: whole variables (group_safe), max_rows from the series, or the argument
  expect_identical(v1_card(o, "plan_paginate_rows", "paginate"), list(max_rows = 26L, min_group_rows = 2L, cont_label = " (Cont.)", split = "group_safe"))
  o20 <- v1_resolve("tflspec_v1/t_summary", c(args, "max_rows: 20"))
  expect_identical(v1_card(o20, "plan_paginate_rows", "paginate")$max_rows, 20L)
  # no titles or footnotes: the report's page: writes them
  expect_null(o$page$titles)
  expect_null(o$page$footnotes)
  expect_null(v1_tpl("t_summary")$page$titles)
})

test_that("SR0746 SR0747 SR0748 SR0749 SR0750 SR0751 SR0757 t_hierarchy: data rows, analysis items and their ids, pages", {
  expect_identical(unlist(v1_tpl("t_hierarchy")$extends), c("page_standard", "style_table"))
  o <- v1_resolve("tflspec_v1/t_hierarchy", c("from: ADAE", "by: [TRT01A]", "hierarchy: [AEBODSYS, AEDECOD]"),
                  top = c("data:", "  - id: rec_sub", "    where: !r TRTEMFL == \"Y\""))
  expect_identical(o$page$rtf_page$margin_left_in, 0.75)
  rows <- v1_rows(o)
  expect_identical(names(rows), c("adsl_sub", "rec_sub"))
  expect_identical(rows$rec_sub$from, "ADAE")
  expect_identical(rows$rec_sub$subjects_in, "adsl_sub")
  expect_identical(as.character(rows$rec_sub$add), "TRT01A")
  # the report's where is on the template's row (same id), not a third row
  expect_identical(as.character(rows$rec_sub$where), "TRTEMFL == \"Y\"")
  an <- v1_an(o)
  expect_identical(names(an), c("BIGN", "HIER"))
  expect_identical(an$HIER$method, "hierarchical")
  expect_identical(an$HIER$analysis_per, "level:ANY,L1,L2")
  # analysis_ids change them
  o2 <- v1_resolve("tflspec_v1/t_hierarchy", c("from: ADAE", "by: [TRT01A]", "analysis_ids: {ANY: ALL, L1: SOC}"))
  expect_identical(v1_an(o2)$HIER$analysis_per, "level:ALL,SOC,L2")
  expect_identical(v1_card(o, "plan_paginate_rows", "paginate"), list(max_rows = 24L, min_group_rows = 2L, cont_label = " (Cont.)", split = "group_force"))
  expect_identical(v1_card(v1_resolve("tflspec_v1/t_hierarchy", c("by: [TRT01A]", "max_rows: 10")),
                           "plan_paginate_rows", "paginate")$max_rows, 10L)
})

test_that("SR0765 SR0766 SR0767 SR0768 SR0769 SR0770 SR0772 SR0778 t_shift: data rows, items, a page a parameter, the filters", {
  expect_identical(unlist(v1_tpl("t_shift")$extends), c("page_standard", "style_table"))
  o <- v1_resolve("tflspec_v1/t_shift", c("by: TRT01A", "from: ADLB", "where: AVISIT == 'WEEK 2'",
                                         "subject_where: AGE >= 65", "analysis_ids: {ALT: SH_ALT}"))
  expect_identical(o$page$rtf_page$margin_left_in, 0.75)
  rows <- v1_rows(o)
  expect_identical(names(rows), c("adsl_sub", "rec_sub"))
  expect_identical(c(rows$rec_sub$from, rows$rec_sub$subjects_in, as.character(rows$rec_sub$add)),
                   c("ADLB", "adsl_sub", "TRT01A"))
  expect_identical(as.character(rows$rec_sub$where), "AVISIT == 'WEEK 2'")
  expect_identical(as.character(rows$adsl_sub$where), "AGE >= 65")
  # no worst record chosen by the template: no then:, the report's rows say it
  expect_null(v1_rows(v1_resolve("tflspec_v1/t_shift", c("by: TRT01A")))$rec_sub$then)
  an <- v1_an(o)
  expect_identical(names(an), c("BIGN", "SHIFT"))
  expect_identical(an$SHIFT$method, "categorical")
  expect_identical(as.character(unlist(an$SHIFT$statistics)), c("n", "N", "p"))
    expect_match(an$SHIFT$analysis_per, "ALT=SH_ALT", fixed = TRUE)
  # a page a parameter, no max_rows argument
  expect_identical(v1_card(o, "plan_paginate_group", "paginate")$col, "param")
  expect_false("max_rows" %in% v1_params("t_shift"))
  expect_false("plan_paginate_rows" %in% v1_cards(o))
})

test_that("SR0785 SR0787 SR0788 SR0789 SR0795 SR0797 l_records: the report's filter, no labels, a column a row, the by errors", {
  cols <- "columns: [{vars: [USUBJID], label: Subject, width: 12}, {vars: [AETERM], width: 30}]"
  o <- v1_resolve("tflspec_v1/l_records", c("from: ADAE", cols, "where: AESER == 'Y'", "subject_where: AGE >= 65"),
                  kind = "listing", top = c("data:", "  - id: lst_sub", "    arrange: [AESTDTC]"))
  rows <- v1_rows(o)
  expect_identical(names(rows), c("adsl_sub", "lst_sub"))
  # the argument where is the row's; a row of the report with the same id adds its own key
  expect_identical(as.character(rows$lst_sub$where), "AESER == 'Y'")
  expect_identical(as.character(rows$adsl_sub$where), "AGE >= 65")
  expect_true("AESTDTC" %in% unlist(rows$lst_sub$arrange))
  # no analysis, no labels: the values as they are
  expect_null(o$ard$analyses)
  expect_false(any(c("plan_labels", "plan_levels") %in% v1_cards(o)))
  # a column a row, its width its own
  lc <- v1_card(o, "plan_listing")$cols
  expect_length(lc, 2L)
  expect_identical(lc[[1L]]$args$width, 12L)
  expect_identical(lc[[2L]]$args$width, 30L)
  # max_rows an argument, the shape fixed
  expect_identical(v1_card(o, "plan_listing")$type, "multiline")
  expect_true("max_rows" %in% v1_params("l_records"))
  expect_false("type" %in% v1_params("l_records"))
  # by_heading with by_break block stops
  expect_error(v1_resolve("tflspec_v1/l_records", c("from: ADAE", cols, "by: [AESEV]", "by_break: block",
                                                  "by_heading: Severity {value}"), kind = "listing"),
               "by_heading")
})

test_that("SR0800 SR0801 SR0803 SR0805 f_km_fn: a KM figure, its look and page, data rows, the legend's N alone", {
  expect_identical(unlist(v1_tpl("f_km_fn")$extends), c("page_standard", "style_figure"))
  o <- v1_resolve("tflspec_v1/f_km_fn", c("population: FAS", "param: OS", "by: TRT01A", "time_unit: weeks"), kind = "figure")
  expect_identical(v1_cards(o), "km_curves")
  expect_identical(o$page$rtf_page$margin_left_in, 0.75)
  rows <- v1_rows(o)
  expect_identical(names(rows), c("adsl_sub", "adtte_sub"))
  expect_identical(c(rows$adtte_sub$subjects_in, as.character(rows$adtte_sub$add)), c("adsl_sub", "TRT01A"))
  expect_identical(as.character(rows$adtte_sub$then), "tte_time(\"weeks\")")
  expect_identical(names(v1_an(o)), "BIGN")
})

test_that("SR0811 SR0812 SR0814 SR0815 SR0816 SR0818 SR0819 SR0821 SR0822 SR0824 SR0825 f_km: rows, the fit, parts, labels, the last card", {
  args <- c("population: FAS", "param: OS", "by: TRT01A")
  o <- v1_resolve("tflspec_v1/f_km", c(args, "subject_where: AGE >= 65"), kind = "figure",
                  top = c("data:", "  - id: adtte_sub", "    arrange: [AVAL]"))
  rows <- v1_rows(o)
  expect_identical(names(rows), c("adsl_sub", "adtte_sub"))
  expect_identical(rows$adsl_sub$population, "FAS")
  expect_identical(as.character(rows$adsl_sub$where), "AGE >= 65")
  expect_identical(c(rows$adtte_sub$subjects_in, as.character(rows$adtte_sub$add)), c("adsl_sub", "TRT01A"))
  expect_identical(as.character(rows$adtte_sub$then), "tte_time(\"months\")")
  # the report's row of the same id adds its key to the template's row
  expect_true("AVAL" %in% unlist(rows$adtte_sub$arrange))
  # the fit is the model item km_fit; the first card draws it, the last renders
  fit <- v1_an(o)$km_fit
  expect_match(as.character(fit$code), "survfit2(Surv(AVAL, CNSR == 0) ~ TRT01A, data = data, conf.type = \"log-log\", conf.int = 0.95)", fixed = TRUE)
  expect_identical(v1_cards(o)[[1L]], "ggsurvfit")
  expect_identical(as.character(v1_card(o, "ggsurvfit")$x), "km_fit")
  expect_identical(utils::tail(v1_cards(o), 1L), "rtfplot")
  expect_identical(names(v1_card(o, "rtfplot")), "render_dpi")
  expect_identical(v1_card(o, "rtfplot")$render_dpi, 300L)
  # a part is a card only when asked for
  expect_false(any(c("add_quantile", "add_confidence_interval") %in% v1_cards(o)))
  o2 <- v1_resolve("tflspec_v1/f_km", c(args, "median_line: true", "conf_band: pointwise"), kind = "figure")
  expect_true(all(c("add_quantile", "add_confidence_interval") %in% v1_cards(o2)))
  # the legend inside the panel is a theme card; the legend's title only when given
  expect_null(v1_card(o, "labs", "labels")$colour)
  expect_identical(v1_card(v1_resolve("tflspec_v1/f_km", c(args, "legend_title: Arm"), kind = "figure"),
                           "labs", "labels")$colour, "Arm")
  # the axes' headings from the unit and the type
  expect_match(v1_card(o, "labs", "labels")$x, "Months", fixed = TRUE)
  expect_match(v1_card(v1_resolve("tflspec_v1/f_km", c(args, "time_unit: weeks"), kind = "figure"),
                       "labs", "labels")$x, "Weeks", fixed = TRUE)
  expect_match(v1_card(o, "labs", "labels")$y, "[Ss]urvival")
  # the curve's look is the figure style's, read in the program
  expect_match(as.character(v1_card(o, "ggsurvfit")$linewidth), "tfl_num(\"line_width\", \"km\")", fixed = TRUE)
  expect_false("line_width" %in% names(.series_read_yaml(file.path(v1_dir(), "series.yml"))$values))
})

test_that("SR0839 SR0840 SR0844 SR0845 SR0846 SR0849 SR0850 the samples: what they take out of their parent and what they call", {
  expect_identical(v1_tpl("sample_dm_rows")$extends, "t_summary")
  o <- v1_resolve("tflspec_v1/sample_dm_rows", c("population: SAF", "by: TRT01A"))
  expect_identical(names(v1_an(o)), c("BIGN", "DM"))
  expect_identical(v1_an(o)$DM$method, "sample_dm_ard_rows")
  a <- names(attr(o, "args"))
  expect_false(any(c("continuous", "categorical", "analysis_ids") %in% a))
  expect_true("dm_rows" %in% a)
  # sample_dm_fn: both steps written with the series' functions
  f <- v1_resolve("tflspec_v1/sample_dm_fn", c("population: SAF", "by: TRT01A"))
  expect_identical(names(v1_an(f)), c("BIGN", "DM"))
  expect_identical(v1_an(f)$DM$method, "sample_dm_ard_rows")
  expect_identical(v1_cards(f)[[1L]], "normalize_ard")
  code <- paste(tfl_content_code(f), collapse = "\n")
  expect_match(code, "sample_dm_table(", fixed = TRUE)
  expect_false(grepl("table_plan(", code, fixed = TRUE))
  # sample_shift_fn: t_shift's rows and cards, the analysis a function's, conditions required
  expect_identical(v1_tpl("sample_shift_fn")$extends, "t_shift")
  cond <- "conditions: [{analysis_id: SH_ALT, param: ALT}]"
  s <- v1_resolve("tflspec_v1/sample_shift_fn", c("by: TRT01A", "from: ADLB", cond))
  t <- v1_resolve("tflspec_v1/t_shift", c("by: TRT01A", "from: ADLB"))
  expect_identical(v1_an(s)$SHIFT$method, "sample_shift_ard")
  expect_identical(s$ard$analysis_data, t$ard$analysis_data)
  expect_identical(v1_cards(s), v1_cards(t))
  expect_false("analysis_ids" %in% names(attr(s, "args")))
  expect_error(v1_resolve("tflspec_v1/sample_shift_fn", c("by: TRT01A", "from: ADLB")),
               "tflspec_v1/sample_shift_fn needs conditions", fixed = TRUE)
})

test_that("SR0852 SR0854 SR0856 the KM samples: a content function, or a function among the cards", {
  a <- c("population: FAS", "param: OS", "by: TRT01A")
  o <- v1_resolve("tflspec_v1/sample_km_fn", a, kind = "figure")
  expect_identical(v1_cards(o)[[1L]], "sample_km_plot")
  code <- paste(tfl_content_code(o), collapse = "\n")
  expect_match(code, "sample_km_plot(", fixed = TRUE)
  expect_false(grepl("ggsurvfit(", code, fixed = TRUE))
  h <- v1_resolve("tflspec_v1/sample_km_hybrid", a, kind = "figure")
  expect_true(all(c("ggsurvfit", "sample_km_legend_theme") %in% v1_cards(h)))
})

test_that("SR0842 SR0847 SR0851 SR0855 SR0858 a series copy without the samples still resolves its layouts", {
  local_test_series(with = "t_summary")
  expect_false(any(grepl("^sample_", list.files(file.path(getOption("tflspec.series_dir"), "tflspec_test", "templates")))))
  o <- v1_resolve("tflspec_test/t_summary", c("population: SAF", "by: TRT01A", "continuous: [AGE]"))
  expect_identical(names(v1_an(o)), c("BIGN", "AGE"))
})

test_that("SR0860 the layouts' required arguments are the ones that must be given", {
  lay <- setdiff(v1_names(), grep("^(page|style)_", v1_names(), value = TRUE))
  defs <- stats::setNames(lapply(lay, function(n) tfl_arg_defs(template = paste0("tflspec_v1/", n))), lay)
  req <- unique(unlist(lapply(defs, function(d) d$name[d$required %in% TRUE])))
  # the group variable, the dataset, the analysis variables, the columns, and
  # what nobody can choose for the report (a toxicity grade's direction)
  known <- c("population", "from", "param", "by", "value", "x", "y", "across", "columns", "conditions",
             "hierarchy", "ref_group", "continuous", "categorical", "events", "direction")
  expect_identical(setdiff(req, known), character())
})

test_that("SR1101 SR1132 SR1123 SR1158 SR1138 SR1151 the two listing-and-summary tables: page_small, a page a pair, max_rows, no Total, a blank between", {
  for (n in c("t_listing_summary", "t_pk_conc")) {
    expect_identical(v1_tpl(n)$extends, "page_small", info = n)
    nm <- paste0("tflspec_v1/", n)
    o <- v1_resolve(nm, c("by: TRT01A", "population: SAF", "from: ADPC", "across: ATPT", "param_var: PARAMCD"))
    expect_identical(o$page$rtf_page$margin_left_in, 0.5, info = n)
    pg <- v1_card(o, "plan_paginate_rows", "paginate")
    expect_identical(pg$heading_at, "title", info = n)
    expect_true(all(c("PARAMCD", "TRT01A") %in% unlist(pg$page_by)), info = n)
    expect_identical(pg$max_rows, 36L, info = n)
    expect_false("plan_total" %in% v1_cards(o), info = n)
    expect_identical(v1_card(o, "plan_blanks", "blanks")$where, "between_parts", info = n)
  }
})

test_that("SR1160 t_pk_conc: from ADPC, param_var PARAMCD, across ATPT, value AVAL, population the series' PK set", {
  d <- tfl_arg_defs(template = "tflspec_v1/t_pk_conc")
  def <- function(p) unlist(d$default[[which(d$name == p)]])
  expect_identical(c(def("from"), def("param_var"), def("across"), def("value")), c("ADPC", "PARAMCD", "ATPT", "AVAL"))
  expect_identical(unname(def("population")), "population_pk")
})

test_that("SR1129 SR1161 the argument tables: the names in the file's order, the required ones", {
  tbl <- function(x) strsplit(x, " ")[[1L]]
  want <- list(
    t_listing_summary = list(tbl("population where subject_where from subject_from subject_vars by param_var across value statistics analysis_ids formats value_cell na subject col_header summary_label cells page_heading decimal_align split_at max_rows empty_text"), tbl("population from by across")),
    t_pk_conc = list(tbl("population where subject_where from subject_from subject_vars blq by param_var across value statistics analysis_ids formats value_cell blq_label na subject col_header summary_label cells page_heading decimal_align split_at max_rows cont_label min_group_rows empty_text"), tbl("by")))
  for (n in names(want)) {
    d <- tfl_arg_defs(template = paste0("tflspec_v1/", n))
    expect_identical(v1_params(n), want[[n]][[1L]], info = n)
    expect_setequal(d$name[d$required %in% TRUE], want[[n]][[2L]])
  }
})

test_that("SR1551 l_records has no `formats`: written in a report, it stops and says a listing prints no statistics", {
  cols <- "columns: [{vars: [USUBJID], label: Subject, width: 12}, {vars: [AETERM], width: 30}]"
  expect_false("formats" %in% v1_params("l_records"))
  # a template that does count keeps it
  expect_true("formats" %in% v1_params("t_summary"))
  e <- tryCatch(v1_resolve("tflspec_v1/l_records", c("from: ADAE", cols, "formats: {mean: 2}"), kind = "listing"),
                error = conditionMessage)
  expect_match(e, "`formats` is no longer read: a listing prints no statistics", fixed = TRUE)
  expect_match(e, "remove `formats`", fixed = TRUE)
  # (the report without `formats` is as before)
  expect_no_error(v1_resolve("tflspec_v1/l_records", c("from: ADAE", cols), kind = "listing"))
})

test_that("SR0796 SR0798 l_records: by_break block with two by variables, and by_break or by_heading without by, stop", {
  cols <- "columns: [{vars: [USUBJID]}]"
  res <- function(...) v1_resolve("tflspec_v1/l_records", c("from: ADAE", cols, ...), kind = "listing")
  expect_error(res("by: [AESEV, AESER]", "by_break: block"), "AESEV")
  expect_error(res("by_break: block"), "by")
  expect_error(res("by_heading: Severity {value}"), "by")
  expect_s3_class(res("by: [AESEV]", "by_break: block"), "tfl_output")
})

test_that("SR0560 the default figure style is style_figure's figure_style: its typed settings are the built-in values", {
  rows <- v1_tpl("style_figure")$figure_style$settings
  typed <- Filter(function(r) !is.null(r$type), rows)
  expect_gt(length(typed), 0L)
  for (r in typed) {
    expect_equal(.fs_get(r$key, r$type), as.character(r$value), info = paste(r$type, r$key))
  }
})
