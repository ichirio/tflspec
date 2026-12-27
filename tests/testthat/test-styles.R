# The study's styles (defaults.yml's `styles:`, a report's `style:`), a
# template's look under the study's layers; study.yml's settings titles_at /
# footnotes_at stop (canon 11-12 :433).

st_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
st_report <- function() tfl_read_outputs(system.file("extdata", "spec-yaml", package = "tflspec"))[["T-14-1-1"]]
st_compact <- function() list(
  data = list(), codelists = list(),
  content = list(tfl_item("plan_style", list(font_size_half_points = 14L), from = "style:compact")),
  page = list(rtf_page = list(margin_left_in = 0.5)))

test_that("tfl_styles() lists the style definitions of the study's series (P9)", {
  s <- st_study()
  ts <- tfl_styles(s)
  expect_identical(names(ts), c("name", "series", "extends", "page_keys"))
  # (plan 21: the styles are definitions of the series; the study's copy of
  # tflspec_v1, its style_table holding the study's cards, P4)
  expect_identical(ts$name, c("page_small", "page_standard",
                              "style_figure", "style_table"))
  expect_true(all(ts$series == "tflspec_v1"))
  expect_true(all(is.na(ts$extends)))
  expect_true(all(c("rtf_page", "rtf_style", "header", "footer") %in%
                    strsplit(ts$page_keys[ts$name == "page_small"], ", ")[[1L]]))
  expect_identical(tfl_styles(system.file("extdata", "spec-yaml", package = "tflspec")), ts)
  expect_error(tfl_styles(1L), "tfl_study_spec")
})

test_that("the series' page_small: a report on [page_small, style_table] gets its margins and font, the same header and footer", {
  s <- st_study()
  o <- st_report()
  # (the report names the style as its template, canon 12-01 :515)
  o$template <- list(name = "tflspec_v1/page_small+style_table")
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
  expect_identical(r0$content[[match("plan_paginate_rows", vapply(r0$content, `[[`, "", "fn"))]]$args$max_rows, 26L)
  # the default report is the series' page_standard: rtfreporter's margins, written out
  expect_identical(r0$page$rtf_page$margin_left_in, 0.75)
  # the same header and footer lines, the sample's tokens filled
  expect_identical(ro$page$header, r0$page$header)
  # (the program line; the standard page has the book page slot under it)
  expect_identical(ro$page$footer[["1"]], r0$page$footer[["1"]])
  code <- paste(tfl_report_code(ro, content = "plan", study = s), collapse = "
")
  expect_match(code, "Sample Pharma", fixed = TRUE)
  expect_match(code, "Page {PAGE} of {TOTAL_PAGES}", fixed = TRUE)
  expect_match(code, "{PROGRAM_FULL}       Generated on: {DATETIME}", fixed = TRUE)
  expect_match(code, "font_size_half_points = 14", fixed = TRUE)
})
