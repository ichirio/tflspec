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
