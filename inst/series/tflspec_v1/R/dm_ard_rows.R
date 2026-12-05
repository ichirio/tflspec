#' The ARD of a demographics table, one definition row at a time
#'
#' tflspec#1097 form 3 (evaluation only, not for merge): the analyses of a
#' summary table from its definition table, one row an analysis variable
#' (as a lab shift table's definitions are read).  Each row's ARD is tagged
#' with that row's `analysis_id`; the rows are returned in the table's
#' `order`.  ARD rows only: no table, no format (the analysis row's
#' `formats:` does that, as form 1's).
#'
#' @param data The subjects (one row a subject).
#' @param by The column variable(s), unquoted.
#' @param defs The definition table: a data frame, a list of rows, or
#'   (form 3b) its YAML file's path under the study's spec folder, with
#'   `analysis_id` (empty: the variable's name), `variable`, `type`
#'   (`continuous` or `categorical`), `statistics` (the statistics, `|`
#'   between them; empty: the type's default), `format`, `label` and
#'   `order` (the table's order; empty: as written).  `format` and `label`
#'   are the table's, not read here.
#' @param denominator The rows a categorical percentage divides by.
#' @param missing Whether a categorical variable's missing values are a
#'   level of their own.
#' @param missing_text That level's text.
#' @return A cards ARD with an `analysis_id` column.
#' @section tflspec:
#' ```yaml
#' label: {en: "Summary ARD from a definition table"}
#' description: "Each definition row's analysis (continuous or categorical), tagged with the row's analysis_id."
#' args:
#'   defs: {type: "rows<analysis_id, variable, type, statistics, format, label, order>|string"}
#'   missing: {type: logical}
#'   missing_text: {type: string}
#' ```
dm_ard_rows <- function(data, by, defs, denominator = data, missing = TRUE,
                        missing_text = "Missing") {
  by <- all.vars(substitute(by))
  # (form 3b: the definition table's file, relative to the study's spec
  # folder, read when the program runs)
  if (is.character(defs) && length(defs) == 1L) {
    defs <- yaml::read_yaml(file.path(get0("path_spec", ifnotfound = "spec"), defs))
  }
  if (!is.data.frame(defs)) {
    cols <- c("analysis_id", "variable", "type", "statistics", "format", "label", "order")
    defs <- as.data.frame(lapply(stats::setNames(cols, cols), function(k) {
      vapply(defs, function(r) if (is.null(r[[k]])) NA_character_ else paste(unlist(r[[k]]), collapse = "|"), "")
    }), stringsAsFactors = FALSE)
  }
  one <- function(x) if (is.null(x) || is.na(x) || !nzchar(x)) NULL else x
  ord <- suppressWarnings(as.numeric(defs$order))
  if (any(!is.na(ord))) defs <- defs[order(ord, seq_len(nrow(defs)), na.last = TRUE), , drop = FALSE]
  blank <- function(d) dplyr::mutate(d, dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")))
  out <- lapply(seq_len(nrow(defs)), function(i) {
    v <- defs$variable[i]
    stats <- one(defs$statistics[i])
    stats <- if (is.null(stats)) NULL else strsplit(stats, "|", fixed = TRUE)[[1L]]
    a <- if (identical(defs$type[i], "continuous")) {
      cards::ard_summary(data, by = dplyr::all_of(by), variables = dplyr::all_of(v),
                         statistic = ~ cards::continuous_summary_fns(
                           stats %||% c("N", "mean", "sd", "median", "min", "max")))
    } else {
      # (as form 1's program: the missing level first, then blanks as NA and
      # the variable's unused levels dropped)
      d <- data
      if (isTRUE(missing)) {
        x <- d[[v]]
        lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)])))
        x <- as.character(x)
        x[is.na(x)] <- missing_text
        d[[v]] <- factor(x, levels = unique(c(lv, missing_text)))
      }
      d <- blank(d)
      if (is.factor(d[[v]])) d[[v]] <- droplevels(d[[v]])
      cards::ard_tabulate(d, by = dplyr::all_of(by), variables = dplyr::all_of(v),
                          denominator = denominator, statistic = ~ stats %||% c("n", "N", "p"))
    }
    a$analysis_id <- one(defs$analysis_id[i]) %||% v
    a
  })
  dplyr::bind_rows(out)
}
