# ============================================================================
#  The fields of study.yml, as data (inst/spec/study_fields.yml)
# ----------------------------------------------------------------------------
#  One list for the key check (.spec_keys), the STUDY_* tokens, the study
#  setup program's variables and tflplanner's screens.  Which field is a
#  token is decided only by the file's `token: true`; no field name is in
#  R code.
# ============================================================================

#' The fields of study.yml
#'
#' The definitions of the fields a study.yml holds -- its name, type and label
#' -- and which of them are tokens.  A field marked `token: true` in
#' `inst/spec/study_fields.yml` is the token `STUDY_<FIELD upper-cased>` of
#' the study: `study_id` gives `{STUDY_ID}`, `title` `{STUDY_TITLE}`, and a
#' key `study_x` would give `STUDY_X`.  Only a marked field is a token,
#' whatever its value is: the maps (`tokens:`, `settings:` ...), R code
#' (`setup:`) and file bookkeeping fields (`spec_version`, `created`,
#' `updated`, which are not study facts) are not marked and make no token.
#' Screens use the same mark for the tokens they offer to insert.
#'
#' @return A data frame, one row a field in the order a file writes them:
#'   `key`, `type` (`"text"`, `"integer"`, `"map"`, `"code"` or
#'   `"timestamp"`), `label_en`, `label_ja`, `token` (is it a token?) and
#'   `token_name` (`"STUDY_ID"` ...; `NA` when it is not one).
#' @seealso [tfl_report_tokens()] (the tokens a report prints),
#'   [tfl_arg_defs()] (the definitions of the functions' arguments)
#' @examples
#' f <- tfl_study_fields()
#' f[f$token, c("key", "token_name", "label_en")]
#' @export
tfl_study_fields <- function() {
  .study_fields_table()
}

.study_fields_cache <- new.env(parent = emptyenv())

.study_fields_table <- function() {
  if (!is.null(.study_fields_cache$table)) return(.study_fields_cache$table)
  f <- system.file("spec", "study_fields.yml", package = "tflspec")
  if (!nzchar(f)) stop("tflspec: inst/spec/study_fields.yml is missing.", call. = FALSE)
  y <- yaml::read_yaml(f, readLines.warn = FALSE)$fields
  one <- function(k, ...) {
    v <- vapply(y, function(e) as.character(e[[k]] %||% NA_character_), "")
    v
  }
  key <- one("key")
  tok <- vapply(y, function(e) isTRUE(e$token), NA)
  lab <- function(l) vapply(y, function(e) as.character(e$label[[l]] %||% NA_character_), "")
  out <- data.frame(key = key, type = one("type"), label_en = lab("en"), label_ja = lab("ja"),
                    token = tok, token_name = ifelse(tok, paste0("STUDY_", toupper(sub("^study_", "", key))),
                                                     NA_character_),
                    stringsAsFactors = FALSE)
  .study_fields_cache$table <- out
  out
}
