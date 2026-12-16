# ============================================================================
#  cells only place statistics (canon 11-10)
# ----------------------------------------------------------------------------
#  A cell template names a statistic the ARD does not have for the rows the
#  cell applies to ({p25} for a variable the ARD gave no p25): rtfreporter
#  prints its `na` ("-") there, by design (a cell's templates may be
#  alternatives, and a plan may serve several ARDs).  In a report the ARD is
#  the report's own, so the build stops instead: the statistic is added to
#  the analysis (or the study's ARD statistics), or the cell is written
#  with another.
#
#  Where: the table's plan, run (.content_table_run()): its data is the
#  ARD the table reads, its `cells` layers the templates, so the two are
#  known together, in a session (tfl_run_output(), tfl_check_build()).
#  Not a token: `{.label}` (a leading dot is rtfreporter's own, the row's
#  label).  A template that is one of several alternatives (an unnamed
#  vector or guards, the first the record can fill wins; one row of
#  cell_rows()) stops only when none of them can be filled.
# ============================================================================

# The templates of one `cells` entry as groups of alternatives: a named
# vector or list is a row each (cell_rows() too), an unnamed one is one row
# whose templates are alternatives (guards: the text after `~`)
.cells_groups <- function(x) {
  texts <- function(z) {
    if (inherits(z, "formula")) z <- z[[length(z)]]
    if (is.character(z)) return(as.character(z))
    if (is.list(z)) return(unlist(lapply(unclass(z), texts), use.names = FALSE))
    character()
  }
  nm <- names(x) %||% rep("", length(x))
  if (is.list(x) || (is.character(x) && any(nzchar(nm)))) {
    if (any(nzchar(nm)) || inherits(x, "cell_rows")) {
      return(Filter(length, lapply(unclass(x), texts)))
    }
  }
  Filter(length, list(texts(x)))
}

# The statistics a template names: its tokens, less a format after `:` and
# the row's own `{.label}`
.cells_tokens <- function(txt) {
  tok <- regmatches(txt, gregexpr("[{][^{}]+[}]", txt))[[1L]]
  nm <- sub(":.*$", "", substr(tok, 2L, nchar(tok) - 1L))
  unique(nm[!startsWith(nm, ".")])
}

# The `cells` the plan holds, by key (a later call replaces a key whole)
.cells_entries <- function(plan) {
  out <- list()
  for (ly in plan$layers) {
    if (identical(ly$kind, "cells")) {
      for (k in names(ly$fields)) out[[k]] <- ly$fields[[k]]
    }
  }
  out
}

# The entry a record takes: its variable, its context, its kind, `default`
# (rtfreporter's order, the spellings cards has used for a context or a kind)
.cells_entry_key <- function(entries, variable, context, kind) {
  alias <- function(x) {
    if (is.na(x)) return(character())
    switch(x, summary = , continuous = c("continuous", "summary"),
           tabulate = , categorical = c("categorical", "tabulate"), x)
  }
  for (k in c(variable, alias(context), alias(kind), "default")) {
    if (k %in% names(entries)) return(k)
  }
  NA_character_
}

# Stops when a cell of the table's plan names a statistic its ARD has not
# for the rows it applies to.  Quiet for what it cannot read: a plan of
# records (not an ARD), stat groups (a template per group).
.cells_vs_ard <- function(plan, id = NULL) {
  d <- plan$data
  if (!inherits(plan, "table_plan") || !is.data.frame(d) ||
      !all(c("variable", "stat_name") %in% names(d)) ||
      any(vapply(plan$layers, function(l) identical(l$kind, "stat_groups"), NA))) {
    return(invisible(plan))
  }
  entries <- .cells_entries(plan)
  if (!length(entries)) return(invisible(plan))
  ctx <- if ("context" %in% names(d)) as.character(d$context) else rep(NA_character_, nrow(d))
  knd <- if (".kind" %in% names(d)) as.character(d$.kind) else rep(NA_character_, nrow(d))
  sn <- as.character(d$stat_name)
  var <- as.character(d$variable)
  rec <- unique(data.frame(variable = var, context = ctx, kind = knd, stringsAsFactors = FALSE))
  rec <- rec[!is.na(rec$variable), , drop = FALSE]
  # (a risk difference's rows, context "diff_hierarchical": a comparison
  # column's cells place them, plan_compare(), not the counts' cells)
  rec <- rec[!rec$context %in% "diff_hierarchical", , drop = FALSE]
  bad <- list()
  for (i in seq_len(nrow(rec))) {
    key <- .cells_entry_key(entries, rec$variable[i], rec$context[i], rec$kind[i])
    if (is.na(key)) next
    have <- unique(sn[!is.na(sn) & var %in% rec$variable[i] &
                        (ctx %in% rec$context[i] | (is.na(ctx) & is.na(rec$context[i])))])
    for (g in .cells_groups(entries[[key]])) {
      miss <- lapply(g, function(txt) setdiff(.cells_tokens(txt), have))
      if (any(lengths(miss) == 0L)) next
      for (tk in unique(unlist(miss[lengths(miss) > 0L]))) {
        nm <- paste0(key, "|", tk)
        b <- bad[[nm]] %||% list(key = key, token = tk, vars = character(), have = character())
        b$vars <- union(b$vars, rec$variable[i])
        b$have <- union(b$have, have)
        bad[[nm]] <- b
      }
    }
  }
  if (!length(bad)) return(invisible(plan))
  lines <- vapply(bad, function(b) sprintf(
    "plan_cells(%s) names {%s}, which the ARD has not for %s (the ARD has: %s)",
    b$key, b$token, paste(utils::head(b$vars, 5L), collapse = ", "),
    paste(b$have, collapse = ", ")), "")
  .ard_stop(sprintf(paste0(
    "%scells only place statistics, and the ARD lacks one a cell names: %s. ",
    "Add the statistic to the report's analysis (`statistics`, or the study's ",
    "ard_statistics.yml), or write the cell with the statistics the ARD has."),
    if (length(id) && !is.na(id)) sprintf("Report %s: ", id) else "",
    paste(unname(lines), collapse = "; ")))
}
