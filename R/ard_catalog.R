# ============================================================================
#  The catalogs an ARD spec is checked against and written from
# ----------------------------------------------------------------------------
#  Which methods an analysis may name (tfl_ard_methods()) and which statistics it
#  may ask for (tfl_ard_statistics()).  The default is the core series'
#  (inst/series/tflspec_v1/ard_methods.yml and ard_statistics.yml, read
#  through the series' folder: .series_part(); canon 12-12, tflspec has
#  none of its own); a company's own are passed as `methods =` / `statistics =` to the
#  functions that use them (a data frame, or the path of its part file,
#  ard_methods.yml / ard_statistics.yml: R/ard_parts.R, R/part_files.R).  The options
#  tflspec.ard_methods / tflspec.ard_statistics carry them inside a call
#  (.set_catalogs(), .with_code_context()); nothing new reads them.
# ============================================================================

#' The methods an analysis row may name
#'
#' An analysis's `method` is one of these keywords, or the name of any
#' function, `pkg::fun` (every `cards::ard_*` and `cardx::ard_*` among
#' them), which is called as `pkg::fun(data, by = , variables = , ...)` with
#' the analysis data first, `by` and `variables` when the row gives them,
#' and the row's `args` after them.  A function whose first argument is not
#' the data (`cardx::ard_survival_survdiff(formula, data)`) takes it the same
#' way once `args` names the first one (`formula = ...`).  The row's
#' `strata` and `denominator` columns are passed as those arguments.
#'
#' The function a keyword calls (its `call`: `cards::ard_summary`,
#' `cards::ard_stack_hierarchical` ...) is that keyword's analysis: it gets
#' the same `statistic =` from `statistics`, the same defaults and the same
#' formats, so either name writes the same code.
#'
#' A function of the study's own is a method too, by its plain name
#' (`ard_riskdiff_mn`), when the study key `source` names the R file that
#' defines it (the ARD program sources it first).  It is called the same
#' way: it takes the analysis data first, `by` and `variables` as bare
#' column names, and gives a cards ARD (class `card`); `population` is
#' there to pass in `args` (`denominator = population`).
#'
#' In `args` and `code`, `data` is the analysis data and `population` the
#' population's subjects.  `args` is read as the arguments of a call, in
#' any order.
#'
#' The `defaults` are read as the arguments of a call too (a nested
#' `list(...)` is one argument).  A row's `args` that gives the same name
#' replaces the default whole: `method.args = list(...)` of a row replaces
#' the default's `method.args`.  The Kaplan-Meier interval's transformation
#' is one: the `defaults` of `km` and `km_diff` are `method.args =
#' list(conf.type = "log-log")` in the default catalog, which is SAS PROC
#' LIFETEST's default and differs from survfit's own default, log.  A
#' company's methods (`methods =`, `options(tflspec.ard_methods = )`) may say
#' another.  The Kaplan-Meier figures read it when their own `conf_type` is
#' not given.  A row that writes the model itself (`x =
#' survival::survfit(...)`) is the author's own R call and gets nothing added.
#'
#' Each keyword has a `label` -- the name a person reads, for a GUI's choice
#' or a heading -- and a one-line `note`, and names its function (`(subjects)` and `(code)` are the two
#' built into the engine), its `kind` -- how its `statistics` are passed:
#' `continuous`, `categorical`, `missing` or `none` -- the arguments it gets unless
#' `args` gives them (`<id>` stands for the subject key), its default
#' statistics and formats.
#'
#' The catalog is the core series' (`ard_methods.yml` of the series
#' `tflspec_v1`, [tfl_series_dir()]: tflspec has no catalog of its own)
#' unless a function that uses it is given `methods =`: a data frame, or the
#' path of its part file ([tfl_read_ard_methods()]).  A study reads its own
#' copy of the series' file.
#'
#' A catalog without a `label` column gets the method's own name as its
#' label.
#'
#' @return A data frame: `method`, `label`, `call`, `kind`, `defaults`,
#'   `statistics`, `formats`, `note`, `form` (a method that calls no
#'   function: `subjects`, `code`; blank: it calls `call`) and
#'   `blank_as_missing` (`true`: the report program counts a blank text value
#'   as missing, not as a level) and `min_n` (the values a group needs: a
#'   group with fewer non-missing values of a variable gives missing
#'   statistics, never an error; blank: no limit) and `makes` (the variables
#'   the call names by itself, from its arguments: `probs=prob | times=time`
#'   says that an analysis with `probs =` has the variable `prob` and one with
#'   `times =` has `time`; the review counts them as analysed; blank: none).
#' @examples
#' tfl_ard_methods()[, c("method", "label", "note")]
#' @export
tfl_ard_methods <- function() {
  src <- .catalog_in_use("ard_methods")
  # (asked for each analysis a report has: made again only when its source
  # is not the one it was made from)
  if (!is.null(.ard_methods_memo$src) && identical(.ard_methods_memo$src, src)) {
    return(.ard_methods_memo$m)
  }
  m <- src
  m[] <- lapply(m, function(v) ifelse(is.na(v), "", v))
  if (!"label" %in% names(m)) m$label <- ""
  m$label[!nzchar(m$label)] <- m$method[!nzchar(m$label)]
  m <- m[c("method", "label", setdiff(names(m), c("method", "label")))]
  .ard_methods_memo$src <- src
  .ard_methods_memo$m <- m
  m
}
.ard_methods_memo <- new.env(parent = emptyenv())

# The default transformation of the Kaplan-Meier interval: the `conf.type` of
# the `method.args = list(...)` in the `defaults` of the `km` method of the
# ARD methods catalog in use (tfl_ard_methods()).  NULL when the catalog
# says none (survfit's own default, log, then applies).  The figures' KM fit
# reads it when their own conf type is not given.
.km_conf_type_default <- function(keys = tfl_ard_methods()) {
  k <- match("km", keys$method)
  d <- if (!is.na(k)) keys$defaults[k]
  if (!length(d) || is.na(d) || !nzchar(d)) return(NULL)
  a <- tryCatch(.args_list(d), error = function(e) list())
  ma <- a[["method.args"]]
  ct <- if (is.call(ma)) as.list(ma)[-1L][["conf.type"]]
  if (is.character(ct) && length(ct) == 1L && !is.na(ct) && nzchar(ct)) ct else NULL
}

#' The statistics an ARD analysis may ask for
#'
#' Each statistic's `kind` -- which methods give it: `continuous`,
#' `categorical`, `missing`, or `result` (what a confidence interval, a test
#' or a model gives) --, its label, the format its `stat_fmt` gets unless the
#' method or the analysis gives another, and, for the continuous statistics
#' cards does not compute itself (CV, geometric mean, percentiles ...), the R
#' function written into the ARD program.
#'
#' An analysis's `formats` are `statistic=format` pairs, `|` between them
#' (`mean=xx.xx | sd=xx.xxx`); `VARIABLE:statistic=format` for one variable
#' only.  A format is `xx.x` (as many x after the point as decimals),
#' `xx.x%` (a proportion as a percent), `xx.x*1000` (the value times 1000,
#' with that many decimals: a rate per 1,000 person-years written from a
#' rate per person-year), a number of decimals, a number of significant
#' digits (`4s`), or `pvalue` (`<0.001`, else 3 decimals).
#'
#' The catalog is the core series' (`ard_statistics.yml` of the series
#' `tflspec_v1`, [tfl_series_dir()]: tflspec has no catalog of its own)
#' unless a function that uses it is given `statistics =`: a data frame, or
#' the path of its part file ([tfl_read_ard_statistics()]).  A study reads
#' its own copy of the series' file.
#'
#' @param kind Only the statistics of these kinds (`"continuous"`,
#'   `"categorical"`, `"missing"`, `"result"`); `NULL` for all.  Another
#'   value gives no rows.
#' @return A data frame: `statistic`, `kind`, `group` (the family it belongs
#'   to, such as `cards` or `spread`), `label`, `fmt` (its default format),
#'   `fun` (the R function, `NA` when cards or cardx computes it), `note`, `min_n`
#'   (the values the statistic needs: fewer non-missing values give missing,
#'   never an error or NaN; `NA`: no limit).
#' @examples
#' head(tfl_ard_statistics("continuous"))
#' @export
tfl_ard_statistics <- function(kind = NULL) {
  d <- .catalog_in_use("ard_statistics")
  if (!is.null(kind)) d <- d[d$kind %in% kind, , drop = FALSE]
  rownames(d) <- NULL
  d
}

# Use `statistics` / `methods` (when given: a data frame, or the path of its
# part file, .spec_part_file()) for the rest of the CALLER:
#   old <- .set_catalogs(statistics, methods); on.exit(options(old), add = TRUE)
.set_catalogs <- function(statistics = NULL, methods = NULL) {
  new <- list(tflspec.ard_statistics = .spec_part_file(statistics, "statistics"),
              tflspec.ard_methods = .spec_part_file(methods, "methods"))
  new <- new[!vapply(new, is.null, NA)]
  if (length(new)) options(new) else list()
}

#' An empty ARD spec
#'
#' The ten sheets with their columns and no rows, and the `study` key a
#' new spec starts with: `id` (the subject key).  The ARD's place is fixed
#' (each report's `output/ard/report/<id>.rds`, a run's collected
#' `output/ard/ard.rds`), so no key names it.
#'
#' @return A list of data frames: `study`, `datasets`, `populations`,
#'   `records`, `objects`, `groups`, `analysis_data`, `analyses`,
#'   `conditions`, `ards`.  `conditions` has only its key columns, `ards`
#'   those and `by`: the others are one for each parameter or call key in use.
#' @examples
#' tpl <- tfl_ard_spec_template()
#' names(tpl)
#' tpl$analyses
#' @export
tfl_ard_spec_template <- function() {
  out <- lapply(.ard_spec_sheets, function(cols)
    as.data.frame(stats::setNames(replicate(length(cols), character(),
                                            simplify = FALSE), cols),
                  stringsAsFactors = FALSE))
  out$study <- data.frame(key = "id", value = .subject_key(),
                          stringsAsFactors = FALSE)
  out
}
