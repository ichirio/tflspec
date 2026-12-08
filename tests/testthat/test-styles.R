# The study's styles (defaults.yml's `styles:`, a report's `style:`), a
# template's look under the study's layers; study.yml's settings titles_at /
# footnotes_at stop (canon 11-12 :433).

st_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
st_report <- function() tfl_read_outputs(system.file("extdata", "spec-yaml", package = "tflspec"))[["T-14-1-1"]]
st_compact <- function() list(
  data = list(), codelists = list(),
  content = list(tfl_item("plan_style", list(font_size_half_points = 14L), from = "style:compact")),
  page = list(rtf_page = list(margin_left_in = 0.5)))

test_that("titles_at / footnotes_at stop (canon :433); titles and footnotes print where they are written", {
  s <- st_study()
  o <- st_report()
  o$page$footnotes <- list(`1` = list(left = "SD: standard deviation."))
  ro <- tfl_resolve_output(o, s)
  code <- tfl_report_code(ro, content = "plan", study = s)
  expect_true(any(grepl("rtf_titles(", code, fixed = TRUE)))
  expect_true(any(grepl("rtf_footnotes(", code, fixed = TRUE)))
  # (no setting moves them: one given in code is not read)
  s$study$settings <- list(titles_at = "header", footnotes_at = "footer")
  expect_identical(tfl_report_code(ro, content = "plan", study = s), code)
  # a study.yml that has one stops, in both readers and in the sheets' converter
  d <- tempfile("st-at-")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  for (k in c("titles_at", "footnotes_at")) {
    write_study_yml(d, c("study_id: S-1", "settings:", paste0("  ", k, ": header")))
    e <- tryCatch(tfl_read_study_spec(d), error = function(e) e)
    expect_s3_class(e, "tflspec_spec_keys")
    expect_identical(e$problems$form, k)
    expect_match(conditionMessage(e), paste0("`settings: ", k, "`: study.yml `settings: ", k,
                                             "` is no longer read: a "))
    expect_error(tflspec:::.tr_study(d, "tfl_tpl()"), k, class = "tflspec_spec_form")
    expect_error(tfl_yaml_from_sheets(list(study = list(settings = stats::setNames(list("header"), k))),
                                      file.path(d, "out")), k, class = "tflspec_spec_form")
  }
})

test_that("a set's content reaches a listing by an allow-list (a listing's own verbs), a figure none", {
  cont <- tflspec:::.tpl_own_style("stf_t02_demog", "stf_t02")$content
  fns <- vapply(cont, `[[`, "", "fn")
  # (stf_t02's content is a table's look: column headers, widths, cell styles)
  expect_true(any(c("plan_col_header", "plan_columns", "plan_cell_style") %in% fns))
  lst <- vapply(tflspec:::.content_for_kind(cont, "listing"), `[[`, "", "fn")
  expect_false(any(c("plan_cell_style", "plan_col_header", "plan_columns", "plan_style") %in% lst))
  expect_true(all(lst %in% tflspec:::.ai_listing_functions))
  items <- list(tfl_item("plan_paginate_rows", list(max_rows = 9L)), tfl_item("plan_blanks", list(where = "records")),
                tfl_item("plan_columns", list(widths = list(a = 1))), tfl_item("plan_stub", list(name = "x")))
  expect_identical(vapply(tflspec:::.content_for_kind(items, "listing"), `[[`, "", "fn"),
                   c("plan_paginate_rows", "plan_blanks"))
  expect_length(tflspec:::.content_for_kind(items, "figure"), 0L)
  expect_identical(tflspec:::.content_for_kind(items, "table"), items)
})

test_that("tfl_styles() lists the style definitions of the study's series (P9)", {
  s <- st_study()
  ts <- tfl_styles(s)
  expect_identical(names(ts), c("name", "series", "extends", "page_keys"))
  # (plan 21: the styles are definitions of the series; the study's copy of
  # tflspec_v1, its standard_table holding the study's cards, P4)
  expect_identical(ts$name, c("small_listing", "small_table", "standard", "standard_figure",
                              "standard_letter", "standard_listing", "standard_table",
                              "standard_table_style"))
  expect_true(all(ts$series == "tflspec_v1"))
  expect_identical(ts$extends[ts$name == "standard"], NA_character_)
  expect_identical(ts$extends[ts$name == "small_table"], "standard_table")
  expect_true(all(c("rtf_page", "rtf_style", "header", "footer") %in%
                    strsplit(ts$page_keys[ts$name == "small_table"], ", ")[[1L]]))
  expect_identical(tfl_styles(system.file("extdata", "spec-yaml", package = "tflspec")), ts)
  expect_error(tfl_styles(1L), "tfl_study_spec")
})

test_that("the series' small_table: a report with style: small_table gets its margins and font, the same header and footer", {
  s <- st_study()
  o <- st_report()
  # (the report names the style as its template, canon 12-01 :515)
  o$template <- list(name = "tflspec_v1/small_table")
  # (plan 21: a style holds the page only -- no content of its own: the
  # report's rows a page are its own, none of the set's)
  o$content <- Filter(function(it) it$fn != "plan_paginate_rows", o$content)
  ro <- tfl_resolve_output(o, s)
  expect_identical(ro$page$rtf_page$margin_left_in, 0.5)
  expect_identical(ro$page$rtf_page$margin_right_in, 0.5)
  expect_identical(ro$page$rtf_style$font_size_half_points, 14L)
  fns <- vapply(ro$content, `[[`, "", "fn")
  expect_false("plan_paginate_rows" %in% fns)
  r0 <- tfl_resolve_output(st_report(), s)
  expect_identical(r0$content[[match("plan_paginate_rows", vapply(r0$content, `[[`, "", "fn"))]]$args$max_rows, 30L)
  # the default report is the series' standard: rtfreporter's margins
  expect_null(r0$page$rtf_page$margin_left_in)
  # the same header and footer lines, the sample's tokens filled
  expect_identical(ro$page$header, r0$page$header)
  expect_identical(ro$page$footer, r0$page$footer)
  code <- paste(tfl_report_code(ro, content = "plan", study = s), collapse = "
")
  expect_match(code, "Sample Pharma", fixed = TRUE)
  expect_match(code, "Page {PAGE} of {TOTAL_PAGES}", fixed = TRUE)
  expect_match(code, "{PROGRAM}", fixed = TRUE)
  expect_match(code, "font_size_half_points = 14", fixed = TRUE)
})
