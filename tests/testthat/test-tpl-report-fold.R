# PR-3b (plan 23): the report fold (R/tpl_report_fold.R), tfl_resolve_output()'s
# one path.  A report is folded on its template's chain (R/tpl_chain.R's
# rules), the report the last definition; the chain's pages are folded too
# (P1) and say where each band, line and key came from (P13).

# a copy of the package's sample study (inst/extdata/spec-yaml) with tflspec_v1
# copied in and its T-14-1-1 on `tmpl`; `cards`, lines for the copy's
# standard_table_style.yml `content:` in place of its own (character(0): none)
fold_study <- function(tmpl = "tflspec_v1/standard_letter+standard_table_style", cards = NULL, env = parent.frame()) {
  d <- withr::local_tempdir("fold", .local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  l <- readLines(f, warn = FALSE)
  l <- l[!grepl("^extends:", l)]
  at <- grep("^template:", l)
  if (length(at)) l[at] <- paste0("template: {name: ", tmpl, "}") else
    l <- append(l, paste0("template: {name: ", tmpl, "}"), after = grep("^kind:", l)[1L])
  writeLines(l, f)
  if (!is.null(cards)) {
    tf <- file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates", "standard_table_style.yml")
    tl <- readLines(tf, warn = FALSE)
    at <- grep("^content:", tl)
    if (length(at)) {
      top <- which(grepl("^[^[:space:]#]", tl) & seq_along(tl) > at[1L])
      end <- if (length(top)) top[1L] - 1L else length(tl)
      tl <- tl[-(at[1L]:end)]
    }
    writeLines(c(tl, if (length(cards)) c("content:", cards)), tf)
  }
  d
}

fold_of <- function(d, id = "T-14-1-1") {
  s <- tfl_read_study_spec(d)
  tflspec:::.report_fold(tfl_read_outputs(d)[[id]], s)
}

test_that(".tpl_def() folds a style chain's pages; each key names the definition that set it", {
  std <- tflspec:::.tpl_def("tflspec_v1/standard_letter")$page
  expect_identical(tflspec:::.tpl_def("tflspec_v1/standard_letter+standard_table_style")$page$header, std$header)
  from <- attr(tflspec:::.tpl_def("tflspec_v1/small_letter+standard_table_style"), "from")$page
  expect_identical(from[["header"]], "small_letter")
  expect_identical(from[["header.first"]], "small_letter")
  expect_identical(from[["header.first.1"]], "small_letter")
  expect_identical(from[["footer.last.1"]], "small_letter")
  expect_identical(from[["rtf_tables.auto_section"]], "small_letter")
  expect_identical(from[["rtf_page"]], "small_letter")
  expect_identical(from[["rtf_page.margin_left_in"]], "small_letter")
  expect_identical(from[["rtf_style.font_size_half_points"]], "small_letter")
})

test_that("a layout's folded page holds the pages of the styles it extends (P1)", {
  d <- tflspec:::.tpl_def("tflspec_v1/tflspec_summary")
  expect_identical(d$page$header, tflspec:::.tpl_def("tflspec_v1/standard_letter")$page$header)
  expect_identical(attr(d, "from")$page[["header.first"]], "standard_letter")
  expect_true(all(c("standard_letter", "standard_table_style") %in% attr(d, "chain")))
})

test_that("the page's origins follow .page_over(): a line, a block, a band, a body", {
  from <- c(header = "s", header.first = "s", header.first.1 = "s", header.first.2 = "s",
            footer = "s", footer.last = "s", footer.last.1 = "s", titles = "l", titles.1 = "l")
  u <- structure(list(), class = "tfl_unset")
  f <- tflspec:::.page_from_over(from, list(header = list(first = list(`2` = list(left = "x")))), "report")
  expect_identical(f[["header.first.2"]], "report")
  expect_identical(f[["header.first.1"]], "s")
  expect_identical(f[["header.first"]], "report")
  f <- tflspec:::.page_from_over(from, list(footer = u), "report")
  expect_identical(f[["footer"]], "report")
  expect_false(any(startsWith(names(f), "footer.")))
  f <- tflspec:::.page_from_over(from, list(titles = list(list(center = "a"), list(center = "b"))), "report")
  expect_identical(f[c("titles.1", "titles.2")], c(titles.1 = "report", titles.2 = "report"))
  f <- tflspec:::.page_from_over(from, list(rtf_page = list(orientation = "landscape")), "report")
  expect_identical(f[["rtf_page.orientation"]], "report")
})

test_that("a code SPEC report on its kind's style takes the style's page, its own lines between", {
  d <- fold_study()
  r <- fold_of(d)
  expect_true(isTRUE(attr(r, "resolved")))
  std <- tflspec:::.tpl_def("tflspec_v1/standard_letter")$page
  expect_identical(r$page$header[["1"]], std$header$first[[1L]])
  expect_identical(r$page$titles[["2"]], list(center = "Demographic Characteristics"))
  expect_true(isTRUE(r$page$rtf_tables$auto_section))
  from <- attr(r, "from")$page
  expect_identical(from[["header.first"]], "standard_letter")
  expect_identical(from[["titles.1"]], "report")
  # (the report's own cards, its analysis rows and data rows as it wrote them;
  # the table's making card normalize_ard() first, written by no layer)
  fns <- vapply(r$content, `[[`, "", "fn")
  expect_identical(fns[1:2], c("normalize_ard", "table_plan"))
  expect_identical(r$content[[1L]]$from, "defaults")
  expect_identical(vapply(r$ard$analyses, function(a) a$id, ""), c("BIGN", "CONT", "CAT"))
  expect_identical(r$ard$analysis_data[[1L]]$id, "adsl_sub")
  expect_identical(r$common$population, "SAF")
})

test_that("the style's cards fold under the report's: by id, then one call per verb (P2, P4)", {
  d <- fold_study(cards = c("  - normalize_ard: {}", "  - id: cells", "    plan_cells: {na: \"-\"}",
                            "  - id: stub", "    plan_stub: {name: row_label, before: true}"))
  r <- fold_of(d)
  fns <- vapply(r$content, `[[`, "", "fn")
  # the creators first; one plan_cells, the style's argument and the report's
  expect_identical(fns[1:2], c("normalize_ard", "table_plan"))
  expect_identical(sum(fns == "plan_cells"), 1L)
  pc <- r$content[[which(fns == "plan_cells")]]$args
  expect_identical(pc$na, "-")
  expect_false(is.null(pc$continuous))
  expect_true("plan_stub" %in% fns)
})

test_that("a report on a small style names the definition that last sets each band (P3)", {
  d <- fold_study("tflspec_v1/small_letter+standard_table_style")
  s <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  st <- tflspec:::.report_fold_style(o, s)
  expect_identical(st$bands, c(header = "small_letter", footer = "small_letter"))
  expect_identical(st$set$page$rtf_page$margin_left_in, 0.5)
  expect_null(st$set$page$titles)
  # (and the series' four page styles, each writing its own bands)
  expect_identical(tflspec:::.setup_style_names(s), c("small_a4", "small_letter", "standard_a4", "standard_letter"))
  sp <- tflspec:::.page_split(o, s)
  expect_identical(sp$band_obj, list(header = "header_small_letter", footer = "footer_small_letter"))
})

test_that("a report's analysis and data rows merge with the template's by id (P7)", {
  d <- fold_study()
  copy_series_templates(d, series = "tflspec_chain", dir = normalizePath(test_path("fixtures", "series")))
  writeLines(c("id: T-9", "kind: table", "label: Chain",
               "template: {name: tflspec_chain/base, by: TRT01A}",
               "data:", "  - {id: adae_sub, where: !r AESER == \"N\"}",
               "analysis:", "  analyses:",
               "    - {id: CAT, variables: [AGE]}",
               "    - {id: NEW, method: categorical, data: adsl_sub, variables: [RACE]}"),
             file.path(d, "outputs", "T-9.yml"))
  r <- fold_of(d, "T-9")
  ids <- vapply(r$ard$analyses, function(a) a$id, "")
  expect_identical(ids, c("BIGN", "CAT", "NEW"))
  expect_identical(unlist(r$ard$analyses[[2L]]$variables), "AGE")
  expect_identical(unlist(r$ard$analyses[[2L]]$by), "TRT01A")
  ad <- r$ard$analysis_data
  expect_identical(vapply(ad, function(a) a$id, ""), c("adsl_sub", "adae_sub"))
})

test_that("a report names a template; a registry template's report takes the study's one series", {
  d <- fold_study()
  s <- tfl_read_study_spec(d)
  expect_identical(tflspec:::.report_fold_series(s), "tflspec_v1")
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  o$template <- NULL
  expect_error(tflspec:::.report_fold(o, s), "names no template")
  copy_series_templates(d, series = "tflspec_chain", dir = normalizePath(test_path("fixtures", "series")))
  expect_error(tflspec:::.report_fold_series(s), "copies several series \\(tflspec_chain, tflspec_v1\\)")
})

test_that("a study of two series copies: what names no series stops naming both, a report that names one folds", {
  d <- fold_study()
  copy_series_templates(d, series = "tflspec_chain", dir = normalizePath(test_path("fixtures", "series")))
  s <- tfl_read_study_spec(d)
  # (nothing names a series: the study's setup, its page, the setup's configurations, a styles list)
  expect_error(tflspec:::.study_setup_code(s), "several series \\(tflspec_chain, tflspec_v1\\)")
  expect_error(tflspec:::.setup_style_names(s), "setup_style_names\\(\\).*several series \\(tflspec_chain, tflspec_v1\\)")
  expect_error(tflspec:::.study_default_page(s), "several series \\(tflspec_chain, tflspec_v1\\); .*`<series>/<template>`")
  expect_error(tfl_styles(s), "tfl_styles\\(\\): the study copies several series \\(tflspec_chain, tflspec_v1\\); pass `series")
  # (a report that names its series reads it; so does its setup)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  expect_no_error(tflspec:::.report_fold(o, s))
  expect_no_error(tflspec:::.page_split(o, s))
  expect_no_error(tfl_styles(s, series = "tflspec_v1"))
  # (a registry template's report names none)
  expect_error(tflspec:::.report_fold_series(s, "T-14-1-1"), "T-14-1-1: the study copies several series")
})

test_that("a study copy made before this tflspec says to copy the series again", {
  d <- fold_study()
  s <- tfl_read_study_spec(d)
  root <- tflspec:::.study_series_root(d)
  unlink(file.path(root, "tflspec_v1", "templates", "standard_table_style.yml"))
  expect_error(tflspec:::.series_style_below(s, "tflspec_v1/standard_letter+standard_table_style"),
               "is not a definition of series tflspec_v1.*copy of series tflspec_v1 is older than this tflspec: copy the series again with tflplanner::tfl_copy_templates\\(.*series = \"tflspec_v1\"")
  # (a package's own series: no copy to say)
  e <- tryCatch(tflspec:::.series_style_below(list(), "tflspec_v1/nothere"), error = conditionMessage)
  expect_match(e, "is not a definition of series tflspec_v1")
  expect_false(grepl("copy the series again", e, fixed = TRUE))
})

test_that("a report on the empty template that writes it all equals the report on a style (21.9)", {
  d <- fold_study(cards = character())
  copy_series_templates(d, templates = "tflspec_chain/empty",
                        dir = normalizePath(test_path("fixtures", "series")))
  s <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  on_style <- tflspec:::.report_fold(o, s)
  # the same report on the empty template, writing the style's page itself
  e <- o
  e$template <- list(name = "tflspec_chain/empty")
  e$page <- tflspec:::.page_over(tflspec:::.tpl_def("tflspec_v1/standard_letter+standard_table_style", d)$page, o$page)
  on_empty <- tflspec:::.report_fold(e, s)
  for (k in c("data", "ard", "content", "page", "codelists", "common")) {
    expect_identical(on_empty[[k]], on_style[[k]], label = k)
  }
  # (where the page came from differs: the report wrote it all)
  expect_true(all(attr(on_empty, "from")$page == "report"))
})

test_that("a report card with `id:` replaces the style's card of that id (P6)", {
  d <- fold_study(cards = c("  - id: cells", "    plan_cells: {na: \"-\"}"))
  s <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  it <- tfl_item("plan_cells", list(na = "n/a"))
  it$id <- "cells"
  o$content <- c(o$content, list(it))
  r <- tflspec:::.report_fold(o, s)
  pc <- Filter(function(it) identical(it$fn, "plan_cells"), r$content)
  expect_length(pc, 1L)
  expect_identical(pc[[1L]]$args$na, "n/a")
})

test_that("a table's making card: one rule for every path (canon 12-01, #1084)", {
  mk <- tflspec:::.making_cards_first
  tp <- list(tfl_item("table_plan", list(cols = "TRT01A")), tfl_item("plan_cells", list()))
  fns <- function(x) vapply(x, function(it) it$fn, "")
  # a table's content with none: one, first, the defaults'
  r <- mk(tp)
  expect_identical(fns(r), c("normalize_ard", "table_plan", "plan_cells"))
  expect_identical(r[[1L]]$from, "defaults")
  expect_identical(r[[1L]]$args, list())
  # the arguments a caller knows (the sheets'), still the defaults' card
  r <- mk(tp, args = list(hierarchy = c("AEBODSYS", "AEDECOD")))
  expect_identical(r[[1L]]$args, list(hierarchy = c("AEBODSYS", "AEDECOD")))
  expect_identical(r[[1L]]$from, "defaults")
  # its own, or one the layers below bring: none more, and the arguments are not read
  own <- c(list(tfl_item("normalize_ard", list(overall = "Any"))), tp)
  expect_identical(mk(own, args = stop("not read")), own)
  expect_identical(mk(tp, args = stop("not read"), below = list(tfl_item("normalize_ard", list()))), tp)
  # a content that makes no table: none (a listing, a figure, nothing)
  li <- list(tfl_item("plan_listing", list()))
  expect_identical(mk(li), li)
  expect_identical(mk(list()), list())
  # a template's items over a layer that makes the table: one
  expect_identical(fns(mk(tp[2L], below = tp[1L])), c("normalize_ard", "plan_cells"))
})

test_that("the setup's band objects are the ones a report's program names: a style's, by its lines or its look (P3)", {
  d <- fold_study("tflspec_v1/big_header")
  tdir <- file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates")
  # a style that changes only the header's look, and a layout that writes a
  # header line
  writeLines(c("name: big_header", "label: A bigger header", "extends: [standard_letter, standard_table_style]",
               "page:", "  rtf_header: {font_size_half_points: 16}"),
             file.path(tdir, "big_header.yml"))
  writeLines(c("name: my_ae", "label: An AE layout", "extends: [standard_letter, standard_table_style]",
               "params:", "  total:", "    type: logical", "    input: pick", "    choices: fixed",
               "    default: false", "    step: analysis", "    tier: usual",
               "    description: A Total column.",
               "page:", "  header:", "    first:", "      '3': {center: AE}"),
             file.path(tdir, "my_ae.yml"))
  s <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  # the header's look last changes in big_header: its object, built from its
  # chain (standard's lines, its own look); the footer stays standard's
  expect_identical(tflspec:::.report_fold_style(o, s)$bands, c(header = "big_header", footer = "standard_letter"))
  # (and the series' four page styles, each writing its own bands)
  expect_identical(tflspec:::.setup_style_names(s),
                   c("big_header", "small_a4", "small_letter", "standard_a4", "standard_letter"))
  expect_identical(tflspec:::.setup_band_styles(s),
                   list(header = c("big_header", "small_a4", "small_letter", "standard_a4", "standard_letter"),
                        footer = c("small_a4", "small_letter", "standard_a4", "standard_letter")))
  sp <- tflspec:::.page_split(o, s)
  expect_identical(sp$band_obj, list(header = "header_big_header", footer = "footer_standard_letter"))
  set <- paste(tfl_report_setup_code(s), collapse = "\n")
  expect_match(set, "header_big_header <- rtf_header\\((?:(?!\\nheader_standard)[\\s\\S])*font_size_half_points = 16",
               perl = TRUE)
  expect_false(grepl("footer_big_header", set, fixed = TRUE))
  # a layout is no setup configuration: a report on one that writes its
  # header names no object for it (its program writes the header itself)
  o$template <- list(name = "tflspec_v1/my_ae")
  expect_identical(tflspec:::.report_fold_style(o, s)$bands[["header"]], "my_ae")
  sp <- tflspec:::.page_split(o, s)
  expect_null(sp$band_obj$header)
  expect_identical(sp$band_obj$footer, "footer_standard_letter")
  expect_false(grepl("header_my_ae", set, fixed = TRUE))
})

test_that("a layout's chain is read before its params are filled: a card all one `{name}` is its function's, no arguments", {
  d <- fold_study()
  s <- tfl_read_study_spec(d)
  for (nm in c("tflspec_summary", "tflspec_hierarchy", "tflspec_shift", "tflspec_listing", "km_1")) {
    sb <- tflspec:::.series_style_below(s, paste0("tflspec_v1/", nm))
    expect_true(length(sb$content) > 0L, label = nm)
  }
  sb <- tflspec:::.series_style_below(s, "tflspec_v1/tflspec_summary")
  fns <- vapply(sb$content, `[[`, "", "fn")
  lab <- sb$content[[match("plan_labels", fns)]]
  expect_identical(lab$args, list())
  expect_identical(lab$id, "labels")
  # (the template's own card: the template's; its style's card: the study default)
  expect_identical(lab$from, "template:tflspec_summary")
  expect_identical(sb$content[[match("plan_stub", fns)]]$from, "defaults")
  # a report on the layout: its items say where they come from
  o <- tfl_output("T-9", "table", template = list(name = "tflspec_v1/tflspec_summary"))
  its <- tflspec:::.series_provenance(list(tfl_item("plan_labels", list(AGE = "Age")),
                                           tfl_item("plan_stub", list(name = "row_label"))),
                                      o, s, "tflspec_v1/tflspec_summary")
  expect_identical(vapply(its, `[[`, "", "from"), c("template:tflspec_summary", "defaults"))
  # its references read the study standard, its style's cards (not the
  # template's own "{name}" spots)
  v <- tfl_study_value(s, "plan_cells.categorical", o)
  expect_identical(v$from, "defaults")
  expect_identical(v$value, tfl_study_value(s, "plan_cells.categorical")$value)
  expect_false(identical(v$value, "{count_cell}"))
})

test_that("a body line whose cells `!unset` all takes is no line; a line written blank stays", {
  pg <- tflspec:::.page_over(list(titles = list(`1` = list(center = "Table X"), `2` = list(center = "Sub"))),
                             list(titles = list(`1` = list(center = tfl_unset()))))
  expect_identical(tflspec:::.report_fold_page(pg)$titles, list(`1` = list(center = "Sub")))
  blank <- list(titles = list(`1` = list(center = tfl_unset()), `2` = list(), `3` = list(center = "B")))
  expect_identical(tflspec:::.report_fold_page(blank)$titles, list(`1` = list(), `2` = list(center = "B")))
})
