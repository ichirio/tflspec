# The study's styles (defaults.yml's `styles:`, a report's `style:`), a
# template's look under the study's layers; study.yml's settings titles_at /
# footnotes_at stop (canon 11-12 :433).

st_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
st_report <- function() tfl_read_outputs(system.file("extdata", "spec-yaml", package = "tflspec"))[["T-14-1-1"]]
st_compact <- function() list(
  data = list(), codelists = list(),
  content = list(tfl_item("plan_style", list(font_size_half_points = 14L), from = "style:compact")),
  page = list(rtf_page = list(margin_left_in = 0.5)))

test_that("a style: the report picks it, its content and page over the defaults, marked; read and written", {
  s <- st_study()
  s$styles <- list(compact = st_compact())
  o <- st_report()
  o$style <- "compact"
  ro <- tfl_resolve_output(o, s)
  ps <- ro$content[[match("plan_style", vapply(ro$content, `[[`, "", "fn"))]]
  expect_identical(ps$from, "style:compact")
  expect_identical(ro$page$rtf_page$margin_left_in, 0.5)
  expect_match(tfl_content_code(ro), "# (study style: compact)", fixed = TRUE, all = FALSE)
  # no style: standard, none in the study -- the defaults alone
  r0 <- tfl_resolve_output(st_report(), s)
  expect_identical(r0$content[[match("plan_style", vapply(r0$content, `[[`, "", "fn"))]]$from, "defaults")
  o$style <- "tight"
  expect_error(tfl_resolve_output(o, s), "no set 'tight'")
  # written into defaults.yml and read back
  d <- withr::local_tempdir()
  dir.create(file.path(d, "spec"))
  s$dir <- d
  tfl_write_study_part(s, "defaults")
  back <- tfl_read_study_spec(d)
  expect_identical(names(back$styles), "compact")
  expect_identical(back$styles$compact$content[[1L]]$from, "style:compact")
  expect_identical(back$styles$compact$page$rtf_page$margin_left_in, 0.5)
})

test_that("a template's look is under the study's layers (they say the look), its shape over them; A = B (summary is layered, hierarchical is not)", {
  skip_if_not_installed("cards")
  s <- st_study()
  k <- length(s$defaults$content) + 1L
  s$defaults$content[[k]] <- tfl_item("plan_paginate_rows", list(max_rows = 40L), from = "defaults")
  o <- tfl_output("T-9", "table", common = list(population = "SAF"),
                  template = list(name = "summary", args = list(
                    by = "TRT01A", continuous = "AGE", categorical = c("AGEGR1", "SEX"))))
  # (extends [defaults], batch 2 (ii)): summary is layered now -- the study's
  # max_rows reaches it through its own reference, the item is the template's
  ro <- tfl_resolve_output(o, s)
  pr <- ro$content[[match("plan_paginate_rows", vapply(ro$content, `[[`, "", "fn"))]]
  expect_identical(pr$args, list(max_rows = 40L, split = "group_safe"))
  expect_identical(pr$from, "template:summary")
  code <- tfl_content_code(ro, pipe = "|>")
  expect_match(code, "  max_rows = 40,", fixed = TRUE, all = FALSE)
  saf <- adsl[adsl$SAFFL == "Y", ]
  ard <- cards::bind_ard(cards::ard_tabulate(saf, variables = TRT01A),
                         cards::ard_summary(saf, by = TRT01A, variables = AGE),
                         cards::ard_tabulate(saf, by = TRT01A, variables = c(AGEGR1, SEX)))
  e <- new.env()
  e$ard <- ard
  suppressMessages(eval(parse(text = code), envir = e))
  tab <- function(p) suppressMessages(rtfreporter::plan_apply(p, "table"))
  b <- suppressMessages(tfl_content_run(ro, ard))
  expect_identical(tab(e$plan), tab(b))
  w <- tfl_template_to_spec(o, s)
  expect_identical(tab(suppressMessages(tfl_content_run(tfl_resolve_output(w, s), ard))), tab(b))
  # an unlayered template (hierarchical): the study's look under, the old order
  o <- tfl_output("T-9", "table", common = list(population = "SAF"),
                  template = list(name = "hierarchical", args = list(population = "SAF",
                                                                 hierarchy = c("AEBODSYS", "AEDECOD"))))
  ro <- tfl_resolve_output(o, s)
  pr <- ro$content[[match("plan_paginate_rows", vapply(ro$content, `[[`, "", "fn"))]]
  # (the study's max_rows over the layout's split, argument by argument)
  expect_identical(pr$args, list(max_rows = 40L, split = "group_force"))
  expect_identical(pr$from, "defaults")
  expect_match(tfl_content_code(ro, pipe = "|>"), "plan_paginate_rows(max_rows = 40)", fixed = TRUE, all = FALSE)
  # B written out: the study's look stays the study's
  w <- tfl_template_to_spec(o, s)
  wp <- Filter(function(it) identical(it$fn, "plan_paginate_rows"), w$content)
  expect_false(any(vapply(wp, function(it) "max_rows" %in% names(it$args), NA)))
  # a report's own look still wins
  o$content <- list(tfl_item("plan_paginate_rows", list(max_rows = 24L)))
  r2 <- tfl_resolve_output(o, s)
  expect_identical(r2$content[[match("plan_paginate_rows", vapply(r2$content, `[[`, "", "fn"))]]$args,
                   list(max_rows = 24L, split = "group_force"))
  # demog is under no study layer but its own references (canon 1.29): its max_rows
  # refers to the study's plan_paginate_rows.max_rows, so the study's 40 reaches it
  od <- tfl_output("T-9", "table", common = list(population = "SAF"),
                   template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE")))
  rd <- tfl_resolve_output(od, s)
  pd <- rd$content[[match("plan_paginate_rows", vapply(rd$content, `[[`, "", "fn"))]]
  expect_identical(pd$args$max_rows, 40L)
})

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

test_that("tfl_styles() lists the series' styles and the study's, and marks the default", {
  s <- st_study()
  ts <- tfl_styles(s)
  expect_true(all(c("name", "source", "default", "page_keys", "content_verbs") %in% names(ts)))
  # (plan 21: the styles are definitions of the series, tflspec_v1's by default)
  expect_identical(ts$name, c("small_listing", "small_table", "standard", "standard_figure",
                              "standard_listing", "standard_table"))
  expect_true(all(ts$source == "series"))
  expect_true(all(c("rtf_page", "rtf_style", "header", "footer") %in%
                    strsplit(ts$page_keys[ts$name == "small_table"], ", ")[[1L]]))
  # (a series' style holds the page only)
  expect_identical(ts$content_verbs[ts$name == "small_table"], "")
  expect_identical(ts$name[ts$default], "standard")
  # the study's own set is listed with source "study"; the default pick
  # (settings.style) is marked; a path is read
  s$styles <- list(acme = st_compact())
  s$study$settings <- list(style = "acme")
  ts2 <- tfl_styles(s)
  expect_identical(ts2$source[ts2$name == "acme"], "study")
  expect_identical(ts2$name[ts2$default], "acme")
  expect_identical(tfl_styles(system.file("extdata", "spec-yaml", package = "tflspec")), ts)
  expect_error(tfl_styles(1L), "tfl_study_spec")
})

test_that("the series' small_table: a report with style: small_table gets its margins and font, the same header and footer", {
  s <- st_study()
  o <- st_report()
  o$style <- "small_table"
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
