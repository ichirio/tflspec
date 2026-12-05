#' The ARD of a demographics table
#'
#' tflspec#1097 evaluation only (not for merge): form 2's analysis, one
#' function for what tflspec_summary writes as two rows (CONT, CAT; its
#' BIGN row stays a row of its own).  Returns a cards ARD: the
#' continuous variables' statistics and the categorical variables' counts and percentages, a missing level of its own.
#'
#' @param data The subjects (one row a subject).
#' @param by The column variable(s), unquoted.
#' @param continuous The continuous variables, in order.
#' @param categorical The categorical variables, in order.
#' @param denominator The rows the percentages divide by.
#' @param overall Whether the rows of every subject (a Total column) are
#'   given too.
#' @param missing Whether a categorical variable's missing values are a
#'   level of their own.
#' @param missing_text That level's text.
#' @param continuous_stats The continuous variables' statistics (not
#'   `statistics`: an analysis row's key of that name keeps those
#'   statistics of the whole ARD, keep_stats()).
#' @return A cards ARD.
#' @section tflspec:
#' ```yaml
#' label: {en: "Demographics ARD", ja: "\u4eba\u53e3\u7d71\u8a08\u306e ARD"}
#' description: "The ARD of a demographics table: N per group, the continuous and the categorical variables."
#' args:
#'   continuous: {type: "list<column>"}
#'   categorical: {type: "list<column>"}
#'   overall: {type: logical}
#'   missing: {type: logical}
#'   missing_text: {type: string}
#'   continuous_stats: {type: "list<string>"}
#' ```
dm_ard <- function(data, by, continuous = character(), categorical = character(),
                   denominator = data, overall = FALSE, missing = TRUE, missing_text = "Missing",
                   continuous_stats = c("N", "mean", "sd", "median", "min", "max")) {
  by <- all.vars(substitute(by))
  blank <- function(d) dplyr::mutate(d, dplyr::across(dplyr::where(is.character), ~ dplyr::na_if(.x, "")))
  with_missing <- function(d, v) {
    x <- d[[v]]
    lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x) & x != ""])))
    x <- as.character(x)
    x[is.na(x) | x == ""] <- missing_text
    d[[v]] <- droplevels(factor(x, levels = unique(c(lv, missing_text))))
    d
  }
  groups <- list(by, if (isTRUE(overall)) character())
  groups <- groups[!vapply(groups, is.null, NA)]
  out <- list()
  for (g in groups) {
    for (v in continuous) {
      out[[length(out) + 1L]] <- cards::ard_summary(
        data, by = dplyr::all_of(g), variables = dplyr::all_of(v),
        statistic = ~ cards::continuous_summary_fns(continuous_stats))
    }
    for (v in categorical) {
      d <- blank(data)
      if (isTRUE(missing)) d <- with_missing(d, v)
      out[[length(out) + 1L]] <- cards::ard_tabulate(
        d, by = dplyr::all_of(g), variables = dplyr::all_of(v),
        denominator = denominator, statistic = ~ c("n", "N", "p"))
    }
  }
  cards::bind_ard(!!!out, .order = FALSE)
}
