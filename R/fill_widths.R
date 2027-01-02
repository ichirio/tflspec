# ============================================================================
#  A study's reports say their column widths (10/26, the user)
# ----------------------------------------------------------------------------
#  A report made on tflplanner's screens, like one of the AI's, should say its
#  column widths, so the person changes numbers rather than adds an argument,
#  and the number of columns is right.  tfl_fill_widths() writes them into a
#  report that has none -- a table's from its built table
#  (tflspec's rule, .tfl_default_widths(), one width a printed column, by name),
#  a listing's columns' from their variables and headers -- and says so with
#  an assumption (item `widths`) in spec/_assumptions.yml.  Its program then
#  writes them too: the widths are in the report.
# ============================================================================

#' Write the default column widths into the reports that have none
#'
#' A report says its column widths: a table's `plan_columns(widths = )`, one
#' width a printed column by name, a listing's `listing_col(width = )`.  For
#' each report of the study that does not, this builds it (its ARD, its
#' plan) and writes tflspec's default widths into its file, as numbers to
#' change: each value column 60 / (n + 1) % of the page (at least 12
#' characters), the row headings the rest -- one value column 70:30, two
#' 60:20:20, three 55:15:15:15; when that leaves the row headings less
#' than their content (at most 30 characters), value columns of 8
#' characters (a cell on two lines), unless that leaves the row headings
#' less than both their content and two value columns (16 characters): then
#' all columns equal and the row headings two;
#' a listing's columns get their widths as described below.  Each
#' report it writes widths into gets an assumption in
#' `spec/_assumptions.yml` (item `widths`), which records that the widths
#' were filled in and are yet to be confirmed.  Its program
#' ([tfl_report_code()]) then writes them too.
#'
#' A report that says its widths, or whose content is R code, is left as it
#' is.  A table that cannot be built (its data missing) is left too, and
#' named in a message.
#'
#' A listing (with its columns in its content, or on a listing template:
#' l_records) whose data can be read gets
#' its widths from `rtfreporter::fit_listing_widths()` instead: the records
#' as its program reads them (its `where`, its subjects), the report's page
#' and font, written as whole numbers (`listing_col(width = )`; for the
#' template, the `width` of each entry of the template's `columns:`
#' argument, written beside `name:`), and
#' its assumption's value is `fitted widths` (else `default widths`).  A
#' column that has a width is never changed; the others are fitted around it.
#' Where the data cannot be read (no ADaM yet, a column the data lacks, an
#' older rtfreporter, columns too many for the page), a listing with its
#' columns in its content gets a first guess from its variables' names and
#' headers, and a template listing is left as it is.  Reading
#' the data never makes the function fail.
#'
#' @param study_dir The study folder.
#' @param output_id The reports, by id; `NULL` (default): every report in
#'   `spec/outputs/`.  An id with no report is an error.
#' @param assumption Add the assumption for each report written (default
#'   `TRUE`).
#' @return The ids of the reports given widths, invisibly.
#' @seealso `tflplanner::tfl_ai_collect_answers()`, which does the same for the AI's
#'   reports.
#' @examples
#' \donttest{
#' d <- file.path(tempdir(), "fill-widths")
#' dir.create(file.path(d, "adam"), recursive = TRUE, showWarnings = FALSE)
#' saveRDS(tflspec::adsl, file.path(d, "adam", "adsl.rds"))
#' dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
#' writeLines(c("spec_version: 3", "study_id: STUDY", "title: Example study",
#'            "settings:", "  output_path: output/tfl", "  program_dir: programs/tfl",
#'            "  file: '{output_id}.rtf'",
#'            "keys: {id: USUBJID}"), file.path(d, "study.yml"))
#' writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.rds}",
#'            "populations:", "  - id: SAF", "    dataset: ADSL",
#'            "    where: !r SAFFL == \"Y\""),
#'            file.path(d, "spec", "data.yml"))
#' writeLines(c("rounding: sas", "tokens: {COMPANY: Sample Pharma, STATUS: DRAFT}"),
#'            file.path(d, "spec", "options.yml"))
#' # (a study reads its own copy of a series: tflplanner makes it in a real study)
#' dir.create(file.path(d, "spec", "series"), showWarnings = FALSE)
#' file.copy(system.file("series", "tflspec_v1", package = "tflspec"),
#'           file.path(d, "spec", "series"), recursive = TRUE)
#' o <- tfl_output("T-1", "table", label = "Demographics",
#'                 template = list(name = "tflspec_v1/page_standard"))
#' o$ard <- list(analyses = list(list(id = "AGE", method = "continuous", dataset = "ADSL",
#'                                    population = "SAF", by = list("TRT01A"),
#'                                    variables = list("AGE"))))
#' o$data <- list(source = "ard")
#' o$content <- list(tfl_item("table_plan", list(cols = "TRT01A",
#'                                              rows = list(group = "variable"))),
#'                   tfl_item("plan_cells", list(continuous = list(
#'                     n = "{N:.0f}", "Mean (SD)" = "{mean:.1f} ({sd:.2f})"))))
#' tfl_write_output(o, file.path(d, "spec", "outputs", "T-1.yml"))
#' ids <- tfl_fill_widths(d)
#' ids
#' # the widths it wrote, in the report
#' x <- readLines(file.path(d, "spec", "outputs", "T-1.yml"))
#' x[seq(grep("plan_columns", x), length.out = 6)]
#' unlink(d, recursive = TRUE)
#' }
#' @export
tfl_fill_widths <- function(study_dir = ".", output_id = NULL, assumption = TRUE) {
  # (the reports asked for, each read from its own file alone, tflplanner#749;
  # NULL: read them all)
  outs <- if (!is.null(output_id)) .read_outputs_some(study_dir, unique(as.character(output_id)))
  if (is.null(outs)) outs <- tfl_read_outputs(study_dir)
  if (!is.null(output_id)) {
    bad <- setdiff(output_id, names(outs))
    if (length(bad)) {
      .ard_stop(sprintf("tfl_fill_widths(): no report %s in %s.",
                        paste(sprintf("'%s'", bad), collapse = ", "),
                        .study_path("outputs", study_dir)))
    }
    outs <- outs[output_id]
  }
  if (!length(outs)) return(invisible(character()))
  paths <- file.path(.outputs_dir(study_dir), paste0(names(outs), ".yml"))
  unset <- .ai_widths_unset(outs)
  # a table whose widths come from the study's defaults (its file says
  # none, the resolved report has them) says its widths already: left
  # alone, quietly
  unset <- setdiff(unset, .ai_widths_inherited(outs[unset], study_dir))
  # the listings: their columns, from their variables and headers
  # (fitted to the data where it can be read, else a guess: tflplanner's R/ai_widths_fit.R)
  lst <- names(outs)[vapply(outs, function(o) identical(o$kind, "listing") && .ai_listing_todo(o, study_dir), NA)]
  # (the study read into sheets once, for the listings and for every table's
  # build: the bridge is the slow part, and the widths written below are not
  # what the ARD is made from)
  # (nothing to fill: not read)
  sheets <- if (length(lst) || length(unset)) {
    tryCatch(tfl_sheets_from_yaml(study_dir, templates = "expand"), error = function(e) NULL)
  }
  lw <- .ai_listing_widths_set(outs[lst], study_dir, sheets = sheets)
  outs[lst] <- lw$outs
  for (id in lw$written) {
    i <- match(id, names(outs))
    tfl_write_output(outs[[i]], paths[i])
  }
  lst <- lw$written
  # the tables: built, their widths from the printed table
  rm(list = ls(.widths_why), envir = .widths_why)
  tab <- .ai_widths_on_read(outs, paths, study_dir, remember = FALSE, sheets = sheets)
  set <- c(lst, tab)
  missed <- setdiff(intersect(unset, names(outs)), set)
  if (length(missed)) {
    why <- vapply(missed, function(id) .widths_why[[id]] %||% "its ARD or table could not be built (see tfl_check_spec(build = TRUE))", "")
    message(paste0(sprintf("tfl_fill_widths(): %s could not be built; no widths written: %s",
                           missed, why), collapse = "\n"))
  }
  if (isTRUE(assumption) && length(set)) {
    old <- .ai_folder_assumptions(study_dir, all = TRUE)
    names(old)[names(old) == "sheet"] <- "where"
    # (one a report: a report given widths again keeps the one it had)
    have <- old$output_id[old$item %in% "widths"]
    aw <- .ai_widths_assumptions(setdiff(set, have), .ai_spec_settings(study_dir)$language,
                                 fitted = lw$fitted)
    if (!is.null(aw)) {
      for (k in setdiff(names(old), names(aw))) aw[[k]] <- NA_character_
      .ai_asm_write(study_dir, rbind(old, aw[names(old)]))
    }
  }
  invisible(set)
}

# The tables among `outs` whose widths the study's defaults give them: the
# report resolved against the study (tfl_resolve_output()) has
# plan_columns(widths = ), though its own file does not.  Their ids.  A
# study that cannot be read, or a report that cannot be resolved, gives
# none (the caller then tries to build it, and says so when it cannot).
.ai_widths_inherited <- function(outs, dir) {
  tabs <- names(outs)[vapply(outs, function(o) identical(o$kind, "table"), NA)]
  if (!length(tabs)) return(character())
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  st <- .study_spec_or_null(".")
  if (is.null(st)) return(character())
  tabs[vapply(tabs, function(id) {
    ro <- tryCatch(tfl_resolve_output(outs[[id]], st), error = function(e) NULL)
    !is.null(ro) && .ai_has_widths(ro)
  }, NA)]
}
