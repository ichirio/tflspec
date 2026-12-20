# The workbook round trip keeps a study's reports as they are (#1373):
# YAML -> tfl_sheets_from_yaml() -> tfl_yaml_from_sheets() -> YAML gives the
# same report files, written over the study's own folder and into a fresh
# one (only the study's copy of its series there, as tflplanner's bridge
# starts).  A rows-type argument (`col_header`, a list of maps), a map, an
# explicit `~` and a whole number come back as written; so do a template
# report's own data rows, analysis and cards (#1379).
# Spec 10-2-6 (SR0630: the round trip keeps the keys) and 10-2-3 (SR0622:
# template reports round trip).

# the reports' files of a study folder: their text by file name
rt_files <- function(d) {
  fs <- sort(list.files(file.path(d, "spec", "outputs"), "[.]yml$", full.names = TRUE))
  stats::setNames(lapply(fs, function(f) paste(readLines(f, encoding = "UTF-8"), collapse = "\n")),
                  basename(fs))
}

# a report file's text as the reader parses it (its tags kept)
rt_parse <- function(txt) {
  yaml::yaml.load(tflspec:::.yaml_flow_tags(txt), handlers = tflspec:::.yaml_handlers())
}

# the study's sheets written back over a copy of the study (`fresh`: into
# a folder with only the study's copy of its series), and the reports' files
rt_back <- function(d, sh, fresh = FALSE) {
  to <- tempfile("rt-back")
  dir.create(file.path(to, "spec"), recursive = TRUE)
  if (fresh) {
    file.copy(file.path(d, "spec", "series"), file.path(to, "spec"), recursive = TRUE)
  } else {
    file.copy(list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE), to, recursive = TRUE)
  }
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  out <- rt_files(to)
  unlink(to, recursive = TRUE)
  out
}

# YAML -> sheets -> YAML is the same, report by report: the parsed YAML,
# and the text.  `drop`: top-level keys no sheet holds, which only the
# file written over gives back (not compared into a fresh folder); `norm`:
# what the sheets are known to write in one form of their own, applied to
# both sides (the text then not compared).  Gives the sheets.
rt_expect_same <- function(d, drop = character(), norm = NULL) {
  before <- rt_files(d)
  expect_no_warning(sh <- suppressMessages(tfl_sheets_from_yaml(d)))
  for (fresh in c(FALSE, TRUE)) {
    after <- rt_back(d, sh, fresh)
    expect_identical(names(after), names(before))
    for (f in names(before)) {
      a <- rt_parse(after[[f]])
      b <- rt_parse(before[[f]])
      gone <- fresh && any(drop %in% names(b))
      if (fresh) b <- b[setdiff(names(b), drop)]
      if (!is.null(norm)) {
        a <- norm(a)
        b <- norm(b)
      }
      expect_identical(a, b, label = sprintf("%s (fresh = %s)", f, fresh))
      if (!gone && is.null(norm)) {
        expect_identical(after[[f]], before[[f]], label = sprintf("%s text (fresh = %s)", f, fresh))
      }
    }
  }
  invisible(sh)
}

# the study of every bundled template's report (helper-every-param.R), each
# report written in full with the template's samples (as a new report of the
# app is: tfl_report_params(sample = TRUE), its `~`s explicit); t_summary's
# with a header of 4 rows and a whole max_rows
rt_template_study <- function(root) {
  d <- ep_study(root)
  s <- tfl_read_study_spec(d)
  for (f in list.files(file.path(d, "spec", "outputs"), "[.]yml$", full.names = TRUE)) {
    o <- tfl_report_params(tfl_read_output(f), s, sample = TRUE)
    if (identical(o$id, "X-t_summary")) {
      o$template$args$col_header <- list(
        list(line = "1", cols = "row_label", text = "Parameter"),
        list(line = "1", cols = ".values", span = "each", text = "{col}"),
        list(line = "2", cols = "row_label", text = "  Statistic"),
        list(line = "2", cols = ".values", span = "each", text = "(N={n})"))
      o$template$args$max_rows <- 26L
    }
    tfl_write_output(o, f)
  }
  d
}

test_that("10-2-3, 10-2-6: every bundled template's sample report: YAML -> sheets -> YAML is the same", {
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- rt_template_study(root)
  # (what is tested: col_header of 4 rows, explicit ~, a whole number)
  y <- rt_parse(rt_files(d)[["X-t_summary.yml"]])$template
  expect_length(y$col_header, 4L)
  expect_true("denominator" %in% names(y) && is.null(y$denominator))
  expect_identical(y$max_rows, 26L)
  # (a template report's own data rows -- here the second data row a
  # denominator may name -- are template_rows rows of YAML, #1379: kept
  # into a fresh folder too)
  sh <- rt_expect_same(d)
  # a list of maps, a map and a ~ are template_rows rows of YAML, named on
  # template_maps; a whole number is the args cell's 26
  m <- sh$template_maps[sh$template_maps$output_id == "X-t_summary", , drop = FALSE]
  expect_true(all(c("col_header", "denominator") %in% m$param))
  r <- sh$template_rows[sh$template_rows$output_id == "X-t_summary", , drop = FALSE]
  expect_identical(r$value[r$param == "denominator"], "~")
  ch <- yaml::yaml.load(r$value[r$param == "col_header"])
  expect_length(ch, 4L)
  expect_identical(ch[[4L]]$text, "(N={n})")
  expect_match(sh$templates$args[sh$templates$output_id == "X-t_summary"], "max_rows = 26(;|$)")
})

# the template study with a template report's own items beside its
# template (#1379): t_summary's own analysis row and cards (one with
# `when:`), f_km's own data row (a figure's: its `data:` list, a `!r`
# where), l_records's own card
rt_own_study <- function(root) {
  d <- rt_template_study(root)
  own <- list(
    `X-t_summary` = c("analysis:",
                      "  - {id: EXTRA, label: Race, method: categorical, data: adsl_all, variables: [RACE]}",
                      "content:", "  - plan_style: {font_size_half_points: 16}",
                      "  - plan_empty: {text: \"No subjects\"}", "    when: {categorical: [SEX]}"),
    `X-f_km` = c("data:", "  - {id: adsl_extra, from: ADSL, where: !r SAFFL == \"Y\"}"),
    `X-l_records` = c("content:", "  - plan_style: {font_size_half_points: 16}"))
  for (id in names(own)) {
    f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
    txt <- readLines(f, encoding = "UTF-8")
    writeLines(c(txt[txt != "content: []"], own[[id]]), f)
    tfl_write_output(tfl_read_output(f), f)
  }
  d
}

test_that("10-2-6, 10-2-3: a template report's own data rows, analysis and cards: YAML -> sheets -> YAML is the same, into a fresh folder too", {
  skip_if_not_installed("haven")
  root <- withr::local_tempdir()
  d <- rt_own_study(root)
  y <- rt_parse(rt_files(d)[["X-t_summary.yml"]])
  expect_identical(y$analysis[[1L]]$id, "EXTRA")
  expect_length(y$content, 2L)
  # (the same report files, over the study's folder and into a fresh one)
  sh <- rt_expect_same(d)
  # each own key one template_rows row of the key's YAML, named on
  # template_maps; nothing said as not kept
  m <- sh$template_maps[startsWith(sh$template_maps$param, "."), , drop = FALSE]
  expect_setequal(m$param[m$output_id == "X-t_summary"], c(".data", ".analysis", ".content"))
  expect_identical(m$param[m$output_id == "X-f_km"], ".data")
  expect_identical(m$param[m$output_id == "X-l_records"], ".content")
  r <- sh$template_rows
  fk <- yaml::yaml.load(r$value[r$output_id == "X-f_km" & r$param == ".data"], handlers = tflspec:::.yaml_handlers())
  expect_identical(fk[[1L]]$id, "adsl_extra")
  expect_s3_class(fk[[1L]]$where, "tfl_r")
  expect_false(any(grepl("own|stay in YAML", sh$not_converted$reason)))
  # (not template arguments: the reports' templates have none of them)
  for (id in c("X-t_summary", "X-f_km", "X-l_records")) {
    b <- tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml")))
    expect_false(any(startsWith(names(b$template$args), ".")))
  }
})

test_that("a whole number written 26.0 comes back 26.0; one written 26 comes back 26", {
  expect_identical(tflspec:::.tpl_cell_value("26"), 26L)
  expect_identical(tflspec:::.tpl_cell_value("26.0"), 26)
  expect_identical(tflspec:::.tpl_cell_text(26), "26.0")
  expect_identical(tflspec:::.tpl_cell_text(26L), "26")
  expect_identical(tflspec:::.tpl_cell_text(0.9), "0.9")
})

test_that("a not-kept warning of the sheets has the class tflspec_sheets_not_kept", {
  local_test_series()
  s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  o <- tfl_output("T-13", "table", label = "Response",
                  template = list(name = "tflspec_test/orr_subgroup", args = list(
                    by = "TRT01A", subgroup_vars = c("SEX", "AGEGR1"),
                    conditions = list(list(subgroup = "SEX", subgroup_lvl = c("F", "M"))))))
  # (a value no YAML can hold: an environment)
  o$template$args$odd <- new.env()
  w <- expect_warning(suppressMessages(tfl_sheets_from_spec(s, list(`T-13` = o))),
                      class = "tflspec_sheets_not_kept")
  expect_match(conditionMessage(w), "not kept: odd", fixed = TRUE)
})

test_that("10-2-6: the DMY-001 study: YAML -> sheets -> YAML is the same", {
  skip_on_cran()
  src <- "/home/tfl/scratch/dry1224/home/tflh/studies/DMY-001"
  skip_if_not(dir.exists(src), "the DMY-001 study is not on this machine")
  root <- withr::local_tempdir()
  file.copy(src, root, recursive = TRUE)
  d <- file.path(root, "DMY-001")
  unlink(file.path(d, c("runs", "output", "logs", "docs", "input")), recursive = TRUE)
  # (a report's `ai:` -- the AI's assumptions -- is on no sheet: kept from
  # the file written over.  Two forms the sheets write of their own: one
  # label a report, the TOC's (this dry run's files have stale ones), and
  # the content's items in the sheets' order, plan_levels() before
  # plan_labels())
  norm <- function(y) {
    y$label <- NULL
    if (is.list(y$content)) {
      fn <- vapply(y$content, function(it) names(it)[1L] %||% "", "")
      y$content <- y$content[order(fn)]
    }
    y
  }
  rt_expect_same(d, drop = "ai", norm = norm)
})
