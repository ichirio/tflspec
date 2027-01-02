#' The functions a study's generated programs call
#'
#' The R code of the functions the programs tflspec writes call.  The main
#' ones are
#' `blank_as_na()` (a character column's `""`, and a factor's, as `NA`: what
#' `study$adam` holds), `set_levels()` (the code lists on a data: each listed column a factor of
#' the codes in the list's order, as the ARD holds them, no labels; a value
#' not listed stops the program; the column keeps a `codelist` mark), `set_study_levels()` (the study's own lists on a data for a variable the report did not define itself: the listed codes first, a value the list lacks after them, no stop), `drop_study_levels()` (after a data's last step: a listed item or visit its records do not have is no level), `listed_levels()` (the levels of a column `set_levels()` put a list on, the values no record has too; NULL for another column: what a records table's `plan_levels()` reads), `adam_codes()` (the codes of one code list
#' of the study's ADaM metadata, `study$adam_meta`, by its OID, in the list's
#' order: what `set_levels(SEX = adam_codes("CL.SEX"))` puts on a dataset;
#' a list the metadata does not have stops the program), `reorder_by()` (a column in another's
#' order when the data has it: `PARAM` by `PARAMN`), `order_levels()` (the arm
#' variables and the categories it names as factors, set in the data step
#' before the ARD: each in its code list's order, else its numeric pair's
#' -- `TRT01A` by `TRT01AN`, `SEX` by `SEXN`, `RACE` by `RACEN` --, else
#' as it is, which the ARD sorts: cards orders text by `order(x, method =
#' "radix")`, the C locale's byte order; a factor already in the data keeps
#' its levels; a blank is missing, not a level; `from = adsl` orders a
#' records data's arm, which has no number of its own, by the matching arm
#' and number of ADSL, the records' values kept and a value ADSL lacks
#' last; a value with two numbers there is an error), `order_arms()` (the arm
#' variables alone: `order_levels()` with no categories), `tte_time()` (a
#' time to event in one unit, days, weeks, months or years: AVAL from its
#' unit AVALU, DAYS when the data has none; two units in the data stop the
#' program; the days in a month etc. the study's `days_per_month` etc. when
#' set, else [tfl_time_unit_days()]), `tag_ard()` (the report, analysis and
#' analysis set in front of an analysis's ARD), `bind_items()` (a report's items into one
#' ARD: no row lost, the columns in order, a statistic twice in one item an error, the
#' same statistic in two items a warning), `fmt_ard()` and
#' `fmt_pvalue()` (formats after a call), `fmt_num()` (a number as text
#' with the decimals asked for, rounded by the study's rule: what a table
#' cell `{x:.2f}` prints), `keep_stats()` (only the
#' statistics asked for), `ard_hierarchical_or_none()` (nested counts,
#' and the ARD of no records: the overall row 0), `complete_hierarchy()` (a
#' nested count's code-list values no subject has, counted 0),
#' `drop_empty_groups()` (the rows of a group no record fell in -- the
#' baseline visit in a change's records, whose level a code list put back
#' -- so its cells stay empty), `keep_min_pct()` (a nested count's terms that
#' a percentage of subjects or more have, in any, every or the Total column or one
#' group's; the other terms' rows dropped), `keep_min_diff()` (the terms whose risk
#' difference from the control group reaches a number of percentage points), `ard_hierarchical_worst()` (a nested count
#' split by the subject's worst level of a graded column, AESEV: a
#' program calls it in place of `ard_hierarchical_or_none()` when it gives
#' `worst`), `ard_event_count()` (the number of events, the records, beside
#' the number of subjects of a row of t_event's count), `ard_risk_diff()` (the
#' difference in the proportion of subjects between two arms in each row of
#' a nested count, with Newcombe's interval: needs the package ratesci, and
#' only a program that calls it; `ard_risk_diff_each()` for several groups
#' against the control group), `relevel_ard()` (an ARD's
#' columns in their code lists' order, after an analysis that is not
#' cards'), `save_ard()` (one report's ARD into its own file,
#' `output/ard/report/<id>.rds`, and what was built into its record,
#' `<id>.csv`), `read_ard()` (one report's ARD from its file; none, or no
#' rows, stops the program, naming the ARD program to run first),
#' `collect_ard()` (the study ARD: the reports' files bound into
#' `output/ard/ard.rds` and their records into `ard_status.csv`; a run calls
#' it once, at its end), `report_ard_file()` (a report's file),
#' `bign_values()` and `bign_drop()` (a table's BIGN rows: the column
#' headings' N, apart from its rows), and what a figure reads an ARD with:
#' `ard_value()` (one statistic, as text),
#' `ard_stats()` (statistics as a data frame) and `ard_fingerprint()` (the
#' fingerprint a report's record holds), `param_labels()` (the text shown for
#' a code of `PARAMCD` that no code list labels: `PARAM`'s in the records, read
#' when the report runs; a code with two or more texts stays a code) and
#' `adam_labels()` (the labels define.xml gives a variable's codes).  Base R, cards,
#' dplyr and rtfreporter's `round_num()` (the study's rounding,
#' `options(rtfreporter.rounding)`); some functions also need cardx,
#' emmeans, mmrm or ratesci.  A study writes them once into a file
#' of its own (tflplanner:
#' `programs/study_helpers.R`, sourced by its setup) and its programs run
#' without tflspec.  [tfl_ard_code()]'s whole program (`part = "all"`)
#' carries the ones it calls.
#'
#' @return The code, one element per line.
#' @examples
#' cat(head(tfl_helpers_code(), 12), sep = "\n")
#' @export
tfl_helpers_code <- function() {
  x <- readLines(system.file("helpers", "study_helpers.R", package = "tflspec"),
                 encoding = "UTF-8")
  # (the `# adds-no-column:` lines are for the data check, which reads the
  # package's own file: they are not written into a study)
  x[!grepl("^#\\s*adds-no-column\\b", x)]
}

# The functions the study helpers define, in the file's order: each
# top-level `name <- function(...)` of tfl_helpers_code(), its lines as the
# file has them, by name.  Parsed, so a one-line function (order_arms()),
# a dot-named one and a body's own braces are read right.  The file is the
# package's own: read once a session
.study_helper_cache <- new.env(parent = emptyenv())
.study_helper_defs <- function() {
  if (!is.null(.study_helper_cache$defs)) return(.study_helper_cache$defs)
  ex <- parse(text = tfl_helpers_code(), keep.source = TRUE)
  is_fn <- vapply(ex, function(e) {
    op <- if (is.call(e)) e[[1L]]
    is.name(op) && as.character(op) %in% c("<-", "=") && is.name(e[[2L]]) &&
      is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function"))
  }, NA)
  defs <- lapply(attr(ex, "srcref")[is_fn], as.character)
  names(defs) <- vapply(ex[is_fn], function(e) as.character(e[[2L]]), "")
  .study_helper_cache$defs <- defs
}

# The lines of the study helpers `fns` (names), in the file's order: each
# one's comment above it, then its definition, a blank line between
.study_helper_blocks <- function(fns) {
  lines <- tfl_helpers_code()
  ex <- parse(text = lines, keep.source = TRUE)
  ref <- attr(ex, "srcref")
  out <- list()
  for (i in seq_along(ex)) {
    e <- ex[[i]]
    nm <- if (is.call(e) && is.name(e[[2L]])) as.character(e[[2L]])
    if (is.null(nm) || !nm %in% fns) next
    from <- ref[[i]][1L]
    top <- from
    while (top > 1L && startsWith(lines[top - 1L], "#")) top <- top - 1L
    out[[length(out) + 1L]] <- c(lines[top:ref[[i]][3L]], "")
  }
  unlist(out)
}

# The functions the study helpers define, by name, in the file's order
.study_helper_fns <- function() names(.study_helper_defs())

# Whether `code` calls one of the functions `fns` (its name, then "("; not
# a longer name that ends with it).  By default the study helpers: code run
# in the session that calls one (set_levels(), tte_time(), fmt_num() ...)
# gets them first, eval(tfl_helpers_code()), as a study's programs get them
# from their setup
.calls_helper <- function(code, fns = .study_helper_fns()) {
  if (!length(fns) || !length(code)) return(FALSE)
  # (a name's dots are dots, not any character)
  pat <- paste0("(^|[^A-Za-z0-9._])(", paste(gsub(".", "\\.", fns, fixed = TRUE), collapse = "|"),
                ")\\(")
  any(grepl(pat, code, perl = TRUE))
}

# The functions of `fns` that `code` calls, in fns's order: the names its
# code uses, parsed (a comment or a string that names one is not a call);
# code that does not parse alone, by .calls_helper()'s name and "("
.helpers_called <- function(code, fns = .study_helper_fns()) {
  # (no code: none; parse(text = NULL) would read the console)
  if (!length(code) || !length(fns)) return(character())
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) return(Filter(function(f) .calls_helper(code, f), fns))
  intersect(fns, all.names(ex))
}
