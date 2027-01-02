# ============================================================================
#  CDISC ARS: siera makes the ARD from the reporting event
# ============================================================================
#
#  siera's readARS() writes one R programme per output from an ARS file; the
#  programme reads each ADaM as `<adam_path>/<DATASET>.csv` (its public
#  contract).  tfl_ars_ard() writes the ADaM there, has siera write the
#  programmes and runs them, each in an environment of its own.  It does not
#  touch the programmes' text, so it keeps working while siera keeps its
#  contract.
# ============================================================================

# The ADaM datasets a reporting event reads, and the variables it names.
.ars_used <- function(re) {
  ds <- character()
  vars <- character()
  cond <- function(w) {
    if (is.null(w)) return(invisible())
    if (!is.null(w$condition)) {
      ds <<- c(ds, w$condition$dataset)
      vars <<- c(vars, paste(w$condition$dataset, w$condition$variable))
    }
    for (z in w$compoundExpression$whereClauses) cond(z)
  }
  for (s in re$analysisSets) cond(s)
  for (s in re$dataSubsets) cond(s)
  for (g in re$analysisGroupings) {
    ds <- c(ds, g$groupingDataset)
    vars <- c(vars, paste(g$groupingDataset, g$groupingVariable))
  }
  for (a in re$analyses) {
    ds <- c(ds, a$dataset)
    vars <- c(vars, paste(a$dataset, a$variable))
  }
  list(datasets = unique(stats::na.omit(ds)), vars = unique(vars))
}

#' Make the ARD of a CDISC ARS reporting event with siera
#'
#' Has siera (pharmaverse) make the ARD the reporting event describes:
#' writes the ADaM it reads as CSV files (siera's programmes read
#' `<DATASET>.csv`), the event as ARS JSON, has [siera::readARS()] write
#' one programme per output, and runs them.  With [tfl_build_ard()] on the
#' same spec this is a round trip: the ARS says the same analyses as the
#' spec when the two ARDs hold the same numbers.  It needs the packages
#' siera and dplyr, and readr for siera's programmes.
#'
#' CSV keeps text and numbers; a date becomes text and a code with leading
#' zeros may become a number.  A variable of the event that is a date, or
#' text of digits with a leading zero, is warned about before it is written.
#'
#' @param ars A [tfl_ars()] written with `profile = "siera"`.
#' @param adam The ADaM: a named list of data frames, or a folder
#'   ([tfl_read_adam()]).
#' @param dir A folder for the CSV files, the JSON and siera's programmes: a new
#'   one, or one with nothing in it.  A folder with files in it is an error.
#' @param keep `TRUE` keeps what was written.  By default it is removed at the
#'   end; a folder that was there before stays.
#' @return The ARD (one data frame, all outputs), with siera's `OutputId`
#'   and `AnalysisId` given back as the spec's `output_id` and the ARS
#'   analysis id.  With `keep = TRUE`, attribute `dir`.
#' @seealso [tfl_ars()], [tfl_build_ard()]
#' @examples
#' \donttest{
#' # siera's programmes read the data with readr
#' if (requireNamespace("siera", quietly = TRUE) &&
#'     requireNamespace("readr", quietly = TRUE) &&
#'     requireNamespace("cards", quietly = TRUE)) {
#'   sp <- tfl_ard_spec(list(
#'     study = data.frame(key = "id", value = "USUBJID"),
#'     datasets = data.frame(dataset = c("ADSL", "ADAE"),
#'                           path = c("adam/ADSL.rds", "adam/ADAE.rds")),
#'     populations = data.frame(population_id = "SAF", dataset = "ADSL",
#'                              where = "SAFFL == \"Y\""),
#'     analyses = data.frame(output_id = "T1", analysis_id = "TEAE",
#'                           method = "hierarchical", dataset = "ADAE",
#'                           population_id = "SAF", where = "TRTEMFL == \"Y\"",
#'                           by = "TRTA", variables = "AEBODSYS | AEDECOD",
#'                           args = "over_variables = TRUE")))
#'   ard <- tfl_ars_ard(tfl_ars(sp, profile = "siera",
#'                              purpose = "PRIMARY OUTCOME MEASURE"),
#'                      list(ADSL = as.data.frame(cards::ADSL),
#'                           ADAE = as.data.frame(cards::ADAE)))
#'   head(ard[, c("OutputId", "variable", "stat_name", "stat")])
#' }
#' }
#' @export
tfl_ars_ard <- function(ars, adam, dir = tempfile("tfl_ars_"), keep = FALSE) {
  if (!inherits(ars, "tfl_ars") || !identical(attr(ars, "profile"), "siera")) {
    .ard_stop("`ars` must be a tfl_ars(profile = \"siera\").")
  }
  # an event the profile left no analysis in: siera has nothing to run (and
  # stops on the empty list of contents with an error of its own)
  if (!length(ars$analyses)) .ard_stop(.ars_siera_none("tfl_ars_ard()", attr(ars, "unmapped")))
  there <- dir.exists(dir)
  if (!there && file.exists(dir)) {
    .ard_stop(sprintf("%s is a file: give a new or an empty folder as `dir`.", dir))
  }
  if (there && length(list.files(dir, all.files = TRUE, no.. = TRUE))) {
    .ard_stop(sprintf("The folder %s has files in it: give a new or an empty folder as `dir`.", dir))
  }
  .ard_need("siera", "tfl_ars_ard()")
  .ard_need("dplyr", "tfl_ars_ard()")
  adam <- tfl_read_adam(adam)
  used <- .ars_used(ars)
  miss <- setdiff(used$datasets, names(adam))
  if (length(miss)) {
    .ard_stop(sprintf("`adam` has no %s.", paste(miss, collapse = ", ")))
  }
  # what CSV cannot keep, among the variables the event names
  risky <- character()
  for (dv in used$vars) {
    p <- strsplit(dv, " ", fixed = TRUE)[[1L]]
    v <- adam[[p[1L]]][[p[2L]]]
    if (is.null(v)) next
    if (inherits(v, c("Date", "POSIXt")) ||
        (is.character(v) && any(grepl("^0[0-9]+$", v)))) risky <- c(risky, dv)
  }
  if (length(risky)) {
    warning("CSV may not keep these as they are (a date, or digits with a ",
            "leading zero): ", paste(sub(" ", ".", risky), collapse = ", "),
            call. = FALSE)
  }
  adam_dir <- file.path(dir, "adam")
  prog_dir <- file.path(dir, "programmes")
  if (!keep) {
    # (all in it is this call's: it was empty.  The names as they are: `[1]` is
    # no pattern)
    on.exit(unlink(path.expand(
      if (there) list.files(dir, all.files = TRUE, full.names = TRUE, no.. = TRUE) else dir),
      recursive = TRUE, expand = FALSE), add = TRUE)
  }
  dir.create(adam_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(prog_dir, recursive = TRUE, showWarnings = FALSE)
  for (d in used$datasets) {
    .csv_write(adam[[d]], file.path(adam_dir, paste0(d, ".csv")), na = "")
  }
  json <- file.path(dir, "ars.json")
  tfl_write_ars_json(ars, json)
  siera::readARS(json, output_path = normalizePath(prog_dir, "/"),
                 adam_path = normalizePath(adam_dir, "/"))
  scripts <- list.files(prog_dir, pattern = "^ARD_.*[.]R$", full.names = TRUE)
  if (!length(scripts)) {
    .ard_stop("siera::readARS() wrote no programme.")
  }
  ards <- lapply(scripts, .ars_run_programme)
  ard <- do.call(dplyr::bind_rows, ards)
  if (requireNamespace("cards", quietly = TRUE)) {
    ard <- tryCatch(cards::tidy_ard_column_order(ard), error = function(e) ard)
  }
  info <- attr(ars, "ids")
  if (!is.null(ard$OutputId)) {
    o <- unique(info[c("siera_output_id", "output_id")])
    k <- match(ard$OutputId, o$siera_output_id)
    ard$OutputId[!is.na(k)] <- o$output_id[k[!is.na(k)]]
  }
  if (!is.null(ard$AnalysisId)) {
    k <- match(ard$AnalysisId, info$siera_id)
    ard$AnalysisId[!is.na(k)] <- info$ars_id[k[!is.na(k)]]
  }
  if (keep) attr(ard, "dir") <- dir
  ard
}

# Run one of siera's programmes in an environment of its own and return its
# ARD.  Its library() lines are left out: its calls name their packages, and
# attaching would change the caller's search path.
.ars_run_programme <- function(path) {
  code <- gsub("^\\s*library\\(", "# library(", readLines(path, warn = FALSE))
  env <- new.env(parent = globalenv())
  eval(parse(text = code, encoding = "UTF-8"), envir = env)
  if (!exists("ARD", envir = env, inherits = FALSE)) {
    .ard_stop(sprintf("siera's programme %s made no `ARD`.", basename(path)))
  }
  get("ARD", envir = env)
}
