# tfl_report_printed_titles(): one report's printed titles, for tflplanner
# (tflplanner#1208): filled, as tfl_combine_rtf()'s TOC lines; bare, as the
# AI check K05 (tflplanner's .ai_printed_titles()) reads them.  A fictional
# study, made-up titles only.

# K05's lines today (tflplanner next 94058d5d, R/ai_review.R
# .ai_printed_titles(), its per-report part, as it is there): the reference
# for fill = FALSE
k05_printed_titles <- function(dir) {
  st <- tryCatch(suppressMessages(tfl_read_study_spec(dir)), error = function(e) NULL)
  if (is.null(st)) return(list())
  out <- list()
  for (f in list.files(.study_path("outputs", dir), pattern = "[.]ya?ml$", full.names = TRUE)) {
    ro <- tryCatch(suppressMessages(suppressWarnings(
      tfl_resolve_output(tfl_read_output(f), st))), error = function(e) NULL)
    if (is.null(ro) || is.null(ro$id)) next
    used <- .page_output_tokens_used(ro$page %||% list())
    if (!length(used)) next
    tk <- tryCatch(tfl_report_tokens(ro, study = st), error = function(e) character())
    v <- unname(as.character(tk[intersect(used, names(tk))]))
    own <- vapply(ro$page$titles %||% list(), function(l) {
      x <- unlist(l[intersect(c("left", "center", "right"), names(l))])
      trimws(paste(x[!is.na(x) & nzchar(x)], collapse = " "))
    }, "")
    out[[ro$id]] <- c(v[nzchar(v)], unname(own))
  }
  out
}

rpt_study <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  d <- file.path(root, "study")
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("spec_version: 3", "study_id: RPT-1",
               "settings: {file: '{output_id}.rtf'}"), file.path(d, "study.yml"))
  writeLines(c("outputs:",
               "  - {id: T-14-1-1, kind: table}",
               "  - {id: T-14-2-1, kind: table}",
               "  - {id: T-14-3-1, kind: table}"),
             file.path(d, "spec", "toc.yml"))
  # (the series' header prints the report's label, title and analysis set)
  copy_series_templates(d, series = "tflspec_v1")
  own <- list("T-14-1-1" = c("label: Demographic Characteristics",
                             "tokens: {OUTPUT_POPULATION: Safety Analysis Set}"),
              "T-14-2-1" = c("label: Disposition", "page:", "  titles:",
                             "    '1': {center: All Randomized Subjects}"),
              "T-14-3-1" = "label: Adverse Events")
  for (id in names(own)) {
    writeLines(c(paste0("id: ", id), "kind: table", "template: {name: tflspec_v1/page_standard}",
                 own[[id]]),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  list(dir = d, root = root)
}

test_that("fill = FALSE: the bare token values, as K05 reads them today (tflplanner#1208)", {
  s <- rpt_study()
  # K05's #1196 case: the header prints them, the report has no page: titles
  expect_identical(tfl_report_printed_titles(s$dir, "T-14-1-1", fill = FALSE),
                   c("Table 14.1.1", "Demographic Characteristics", "Safety Analysis Set"))
  # every report, on the same inputs: K05's lines
  k05 <- k05_printed_titles(s$dir)
  expect_setequal(names(k05), c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  st <- tfl_read_study_spec(s$dir)
  for (id in names(k05)) {
    expect_identical(tfl_report_printed_titles(st, id, fill = FALSE), k05[[id]])
  }
  # the page's own titles follow the tokens' values
  expect_identical(tail(k05[["T-14-2-1"]], 1L), "All Randomized Subjects")
})

test_that("fill = TRUE: the lines tfl_combine_rtf() writes in its TOC (tflplanner#1208)", {
  s <- rpt_study()
  rtf <- file.path(s$root, "output")
  dir.create(rtf)
  for (id in c("T-14-1-1", "T-14-2-1", "T-14-3-1")) {
    doc <- rtfreporter::rtf_titles(
      rtfreporter::rtf_tables(rtfreporter::rtf_document(),
                              data.frame(Parameter = "Age", Value = "51.0")),
      list(c(id, "Fictional")))
    rtfreporter::generate_rtfreport(doc, file.path(rtf, paste0(id, ".rtf")), overwrite = TRUE)
  }
  res <- tfl_combine_rtf(s$dir, rtf, output_file = file.path(s$root, "all.rtf"))
  expect_identical(tfl_report_printed_titles(s$dir, "T-14-1-1"),
                   c("Table 14.1.1", "Demographic Characteristics", "(Safety Analysis Set)"))
  for (i in seq_len(nrow(res$included))) {
    lines <- tfl_report_printed_titles(s$dir, res$included$output_id[i])
    expect_identical(paste(lines, collapse = " "), res$included$toc[i])
  }
})

test_that("tfl_report_printed_titles(): its arguments checked", {
  s <- rpt_study()
  expect_error(tfl_report_printed_titles(s$dir, "T-9"), "no report T-9")
  expect_error(tfl_report_printed_titles(s$dir, c("T-14-1-1", "T-14-2-1")), "single string")
  expect_error(tfl_report_printed_titles(s$dir, "T-14-1-1", fill = NA), "TRUE or FALSE")
  expect_error(tfl_report_printed_titles(list(), "T-14-1-1"), "tfl_read_study_spec")
})

# tfl_reports_printed_titles(): several reports, the study read once
# (tflspec#1389)
rpts_same_as_one <- function(dir, label) {
  st <- suppressMessages(tfl_read_study_spec(dir))
  q <- function(x) suppressMessages(suppressWarnings(x))
  for (fill in c(TRUE, FALSE)) {
    all <- q(tfl_reports_printed_titles(st, fill = fill))
    expect_identical(names(all), names(q(tfl_read_outputs(dir, skip_bad = TRUE))))
    for (id in names(all)) {
      one <- tryCatch(q(tfl_report_printed_titles(st, id, fill = fill)), error = function(e) e)
      if (inherits(one, "error")) {
        expect_s3_class(all[[id]], "tflspec_printed_titles_error")
      } else {
        expect_identical(all[[id]], one, label = paste0(label, " ", id, " (fill = ", fill, ")"))
      }
    }
  }
  invisible(all)
}

test_that("tfl_reports_printed_titles(): each element as tfl_report_printed_titles() (#1389)", {
  s <- rpt_study()
  st <- tfl_read_study_spec(s$dir)
  all <- tfl_reports_printed_titles(st, c("T-14-2-1", "T-14-1-1"), fill = FALSE)
  expect_identical(names(all), c("T-14-2-1", "T-14-1-1"))
  expect_identical(all[["T-14-1-1"]],
                   c("Table 14.1.1", "Demographic Characteristics", "Safety Analysis Set"))
  rpts_same_as_one(s$dir, "rpt")
  fx <- test_path("fixtures", "programs-family", "study")
  for (sd in c("sample", "sample-company")) {
    d <- file.path(withr::local_tempdir(), sd)
    dir.create(d)
    file.copy(list.files(file.path(fx, sd), full.names = TRUE, all.files = TRUE, no.. = TRUE), d,
              recursive = TRUE)
    expect_gt(length(rpts_same_as_one(d, sd)), 10L)
  }
  rpts_same_as_one(ep_study(withr::local_tempdir()), "ep_study")
})

test_that("tfl_reports_printed_titles(): a named list, a failing report stops no other (#1389)", {
  s <- rpt_study()
  # (one report that cannot be read)
  writeLines(c("id: T-14-9-1", "kind: table", "template: [oops"),
             file.path(s$dir, "spec", "outputs", "T-14-9-1.yml"))
  got <- suppressWarnings(tfl_reports_printed_titles(s$dir, c("T-14-1-1", "T-9", "T-14-9-1", "T-14-1-1")))
  expect_type(got, "list")
  expect_identical(names(got), c("T-14-1-1", "T-9", "T-14-9-1", "T-14-1-1"))
  expect_identical(got[[1L]], c("Table 14.1.1", "Demographic Characteristics", "(Safety Analysis Set)"))
  expect_identical(got[[4L]], got[[1L]])
  for (i in 2:3) {
    expect_s3_class(got[[i]], c("tflspec_printed_titles_error", "error"))
    expect_match(conditionMessage(got[[i]]), names(got)[i], fixed = TRUE)
  }
  # (every report: the readable ones, in tfl_read_outputs() order)
  all <- suppressWarnings(tfl_reports_printed_titles(s$dir))
  expect_identical(names(all), c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  unlink(file.path(s$dir, "spec", "outputs", "T-14-9-1.yml"))
  # (one report's titles: a list still)
  one <- tfl_reports_printed_titles(s$dir, "T-14-3-1")
  expect_type(one, "list")
  expect_identical(one[[1L]], tfl_report_printed_titles(s$dir, "T-14-3-1"))
  empty <- tfl_reports_printed_titles(s$dir, character())
  expect_identical(empty, stats::setNames(list(), character()))
  # (its arguments)
  expect_error(tfl_reports_printed_titles(s$dir, 1), "character vector")
  expect_error(tfl_reports_printed_titles(s$dir, fill = NA), "TRUE or FALSE")
  expect_error(tfl_reports_printed_titles(list()), "tfl_read_study_spec")
})

test_that("tfl_reports_printed_titles(): the study's reports read once (#1389, CONTRIBUTING Performance)", {
  s <- rpt_study()
  st <- tfl_read_study_spec(s$dir)
  n <- 0L
  rd <- asNamespace("tflspec")$.read_outputs_files
  local_mocked_bindings(.read_outputs_files = function(...) {
    n <<- n + 1L
    rd(...)
  })
  tfl_reports_printed_titles(st, fill = FALSE)
  expect_identical(n, 1L)
  tfl_reports_printed_titles(st, c("T-14-1-1", "T-14-2-1", "T-14-3-1"))
  expect_identical(n, 2L)
})

test_that("a report without its own label: has none; a template's label is never its title", {
  s <- rpt_study()
  st <- suppressMessages(tfl_read_study_spec(s$dir))
  f <- file.path(s$dir, "spec", "outputs", "T-14-3-1.yml")
  tpl_label <- "Standard page, Letter"
  # without label: the resolved report has none, the title is empty
  writeLines(c("id: T-14-3-1", "kind: table", "template: {name: tflspec_v1/page_standard}"), f)
  ro <- suppressMessages(suppressWarnings(tfl_resolve_output(tfl_read_output(f), st)))
  expect_true(is.na(ro$label %||% NA))
  tl <- tfl_report_printed_titles(s$dir, "T-14-3-1")
  expect_false(any(grepl(tpl_label, tl, fixed = TRUE)))
  p <- suppressWarnings(suppressMessages(tfl_check_spec(s$dir, adam = FALSE)))
  r <- p[p$output_id == "T-14-3-1" & p$item == "label" & p$part == "report", , drop = FALSE]
  expect_identical(r$level, "error")
  expect_match(r$message, "has no `label:`", fixed = TRUE)
  # with label: its own, and the template's label is not printed
  writeLines(c("id: T-14-3-1", "kind: table", "label: Adverse Events",
               "template: {name: tflspec_v1/page_standard}"), f)
  ro <- suppressMessages(suppressWarnings(tfl_resolve_output(tfl_read_output(f), st)))
  expect_identical(ro$label, "Adverse Events")
  tl <- tfl_report_printed_titles(s$dir, "T-14-3-1")
  expect_true("Adverse Events" %in% tl)
  expect_false(any(grepl(tpl_label, tl, fixed = TRUE)))
})
