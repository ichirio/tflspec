# ============================================================================
#  The population flags, the subject key and the subject-level data
# ----------------------------------------------------------------------------
#  One table of ADaM's population flags (inst/spec/population_flags.csv):
#  tflspec and tflplanner (the analysis sets it makes, the AI setup, the
#  condition form, a TOC's words) read it, so a flag gets the same set id
#  on every path.  The set ids are internal names: no spec row names them.
#  The subject key (study.yml `keys: id`, USUBJID by default) and the
#  subject-level data (ADSL) each have one helper; the code asks them and
#  does not write the names.
# ============================================================================

#' ADaM's population flags
#'
#' The population flags tflspec and tflplanner know, with the analysis set
#' each one makes: one table (`inst/spec/population_flags.csv`) that every
#' place reads, so a flag gets the same set id whichever way the study is
#' set up.  The set ids are internal names, not ones a standard defines.
#' A flag the table does not have makes the set named by the flag without
#' its `FL` (`EVALFL` makes `EVAL`); when a study has two flags of one set
#' id (`PPROTFL` and `PPSFL`), the second one's id gets a number (`PPS2`).
#'
#' @return A data frame, a row a flag: `flag` (`"SAFFL"` ...), `set_id`
#'   (`"SAF"` ...), `label` (the set's name, `"Safety Analysis Set"`),
#'   `toc_words` (a list column: the lower-case words a TOC may call the
#'   set by; empty when none) and `order` (where a form lists the flag
#'   among the population flags; `NA`: after those, as the data has it).
#' @examples
#' f <- tfl_population_flags()
#' f[, c("flag", "set_id", "label")]
#' @export
tfl_population_flags <- function() {
  if (!is.null(.pop_flags_cache$table)) return(.pop_flags_cache$table)
  f <- system.file("spec", "population_flags.csv", package = "tflspec")
  if (!nzchar(f)) stop("tflspec: inst/spec/population_flags.csv is missing.", call. = FALSE)
  d <- .csv_read(f, stringsAsFactors = FALSE, na.strings = "", colClasses = "character")
  w <- ifelse(is.na(d$toc_words), "", d$toc_words)
  out <- data.frame(flag = d$flag, set_id = d$set_id, label = d$label, stringsAsFactors = FALSE)
  out$toc_words <- lapply(strsplit(w, "|", fixed = TRUE), as.character)
  out$order <- as.integer(d$order)
  .pop_flags_cache$table <- out
  out
}

.pop_flags_cache <- new.env(parent = emptyenv())

# The subject key of a study: its `keys: id` (an ARD spec's `study` rows,
# key `id`), USUBJID when it has none or `x` is NULL
.subject_key <- function(x = NULL) {
  st <- if (is.list(x)) x$study
  v <- if (is.data.frame(st) && all(c("key", "value") %in% names(st))) st$value[match("id", st$key)]
  if (length(v) == 1L && !is.na(v) && nzchar(v)) v else "USUBJID"
}

# The subject-level data, one row a subject: ADSL.  No study key names it
# yet; when one does, this is the one place that reads it.
.subject_data <- function() "ADSL"
