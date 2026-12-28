# A report's own `where:` (`!is.na(USUBJID)`) and own `then:`
# (`dplyr::filter(!is.na(USUBJID))`) on a data row its template has too let every
# record through, so the finished RTF must be the same as without them
# (SR1379, SR1380).  Every template of the series (ep_reports), every data row of
# its resolved report.  By default a short form of five templates (about 4
# minutes); every template with TFLSPEC_HEAVY=true (about 14 minutes).  Run the
# full form when a template, the merge of a report's data rows with its
# template's (where, then) or the data step of the program changes, and before
# a release.

sw_short <- c("f_forest_hr", "f_km", "t_by_visit", "t_hierarchy", "t_listing_summary")
# a report of the template that stops before the row is looked at (no own row involved),
# or whose base run is no use as it stands: named, with the reason
sw_excused <- c(
  f_scatter_ref = "its report here makes no ARD, and the study has several records a subject where the figure draws one")

sw_lines <- function(tp) {
  l <- ep_reports[[tp]]
  # (the forest plot: the study's data has SAF and a Control arm)
  if (tp == "f_forest_hr") {
    l <- sub("  ref_group: Drug X", "  ref_group: Control", l, fixed = TRUE)
    l <- sub("  param: OS", "  param: OS\n  population: SAF", l, fixed = TRUE)
  }
  unlist(strsplit(l, "\n", fixed = TRUE))
}

sw_run <- function(d, lines, id = "X-1") {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), lines), f)
  on.exit(unlink(f))
  r <- tryCatch({
    st <- tfl_read_study_spec(d)
    suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = TRUE)))
    suppressWarnings(suppressMessages(tfl_run_output(tfl_read_output(f), dir = d)))
    NULL
  }, error = function(e) paste("STOP:", gsub("\\s+", " ", conditionMessage(e))))
  if (!is.null(r)) return(list(stop = r))
  o <- list.files(d, paste0("^", id, "[.]rtf$"), recursive = TRUE, full.names = TRUE)
  if (!length(o)) return(list(stop = "no rtf"))
  t <- gsub(id, "ID", readLines(o[1L], warn = FALSE))
  t <- gsub("[0-9]{2}[A-Za-z]{3}20[0-9]{2} +[0-9:]+", "T", t)
  unlink(o)
  list(text = t)
}

test_that("SR1379/SR1380: an own where and an own then that let every record through leave each template's RTF the same, row by row", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir("own-where-sweep")
  suppressMessages(tplfig_study(file.path(d, "s"), c("adsl", "adae", "adtte", "adlb", "adrs", "advs"), id = "SW-1"))
  d <- file.path(d, "s")
  suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", names(ep_reports))))
  tps <- names(ep_reports)
  if (!identical(Sys.getenv("TFLSPEC_HEAVY"), "true")) tps <- intersect(tps, sw_short)
  own <- c(where = "!is.na(USUBJID)", then = "dplyr::filter(!is.na(USUBJID))")
  # the excused ones still stop; one that works again must leave the list
  for (tp in names(sw_excused)) {
    expect_false(is.null(sw_run(d, sw_lines(tp))$stop), info = paste(tp, "works again: take it off sw_excused (", sw_excused[[tp]], ")"))
  }
  for (tp in setdiff(tps, names(sw_excused))) {
    L <- sw_lines(tp)
    base <- sw_run(d, L)
    if (!is.null(base$stop)) {
      # (a report that does not run as it stands is not a sweep's: say which)
      expect_true(FALSE, info = paste(tp, "does not run as it stands:", substr(base$stop, 1, 160)))
      next
    }
    f <- withr::local_tempfile(fileext = ".yml")
    writeLines(c("id: X-1", L), f)
    o <- tfl_template_resolve(tfl_read_output(f), study = NULL)
    # (the resolved rows are the ARD's analysis data; a listing's stay in `data`)
    ids <- unique(unlist(lapply(c(o$ard$analysis_data, o$data), function(r) if (is.list(r)) as.character(unlist(r$id))[1L])))
    expect_true(length(ids) > 0L, info = paste(tp, "has no data row to sweep"))
    for (row in ids) for (k in names(own)) {
      x <- sw_run(d, c(L[1L], "data:", paste0("  - id: ", row), paste0("    ", k, ": !r '", own[[k]], "'"), L[-1L]))
      info <- paste(tp, row, k)
      expect_null(x$stop, info = paste(info, x$stop))
      if (is.null(x$stop)) expect_identical(x$text, base$text, info = info)
    }
  }
})

test_that("SR1380: a report's own then on the subjects' row, with no page_by, builds (a template step that fills to nothing is left out)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir("own-then-nopage")
  suppressMessages(tplfig_study(file.path(d, "s"), c("adsl", "adae"), id = "SW-2"))
  d <- file.path(d, "s")
  suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", c("t_summary", "t_event", "t_hierarchy"))))
  for (tp in c("t_summary", "t_event", "t_hierarchy")) {
    L <- sw_lines(tp)
    x <- sw_run(d, c(L[1L], "data:", "  - id: adsl_sub", "    then: !r dplyr::mutate(AGE = AGE + 1)", L[-1L]))
    expect_null(x$stop, info = paste(tp, x$stop))
  }
})
