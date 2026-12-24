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
#  A row is judged as rtfreporter fills it: by any context of its variable
#  under the same cells entry (#1332).
#
#  Where: the table's plan, run (.content_table_run()): its data is the
#  ARD the table reads, its `cells` layers the templates, so the two are
#  known together, in a session (tfl_run_output(), `tfl_check_spec(build = TRUE)`).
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

# The rows the plan's cells place: without the ones a comparison column takes
# (plan_compare(), a test's p-value beside the arms), told apart as
# rtfreporter does it (widen_ard()): no value for a column key, in a context
# no row of the arms has.  Every other row stays, so a statistic a variable's
# own cells name is still looked for.
.cells_body_rows <- function(d, plan) {
  compare <- any(vapply(plan$layers, function(l) identical(l$kind, "compare"), NA))
  keys <- intersect(setdiff(as.character(unlist(plan$roles$cols)), ".stat_group"), names(d))
  if (!compare || !length(keys) || !"context" %in% names(d)) return(d)
  no_key <- Reduce(`|`, lapply(keys, function(k) is.na(d[[k]])))
  d[!(no_key & !d$context %in% d$context[!no_key]), , drop = FALSE]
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
  d <- .cells_body_rows(d, plan)
  ctx <- if ("context" %in% names(d)) as.character(d$context) else rep(NA_character_, nrow(d))
  knd <- if (".kind" %in% names(d)) as.character(d$.kind) else rep(NA_character_, nrow(d))
  sn <- as.character(d$stat_name)
  var <- as.character(d$variable)
  rec <- unique(data.frame(variable = var, context = ctx, kind = knd, stringsAsFactors = FALSE))
  rec <- rec[!is.na(rec$variable), , drop = FALSE]
  # (a risk difference's rows, context "diff_hierarchical": a comparison
  # column's cells place them, plan_compare(), not the counts' cells)
  rec <- rec[!rec$context %in% "diff_hierarchical", , drop = FALSE]
  # rtfreporter fills a cell row from each (variable, context) record on its
  # own, and a row one record cannot fill is filled by another of the same
  # variable whose cells are the same entry (widen_ard(): its records
  # grouped by variable and context, each looked up by .ard_lookup_cells()):
  # a variable summarised by two analyses, n from one and the mean's CI
  # from the other.  So a row stops only when no context of its variable
  # under that entry has every statistic one of its templates names.
  rec$key <- vapply(seq_len(nrow(rec)), function(i)
    .cells_entry_key(entries, rec$variable[i], rec$context[i], rec$kind[i]), "")
  rec <- rec[!is.na(rec$key), , drop = FALSE]
  have_of <- function(i) unique(sn[!is.na(sn) & var %in% rec$variable[i] &
    (ctx %in% rec$context[i] | (is.na(ctx) & is.na(rec$context[i])))])
  bad <- list()
  for (vk in unique(paste(rec$variable, rec$key, sep = "\r"))) {
    ii <- which(paste(rec$variable, rec$key, sep = "\r") == vk)
    key <- rec$key[ii[1L]]
    haves <- lapply(ii, have_of)
    for (g in .cells_groups(entries[[key]])) {
      toks <- lapply(g, .cells_tokens)
      filled <- vapply(haves, function(h)
        any(vapply(toks, function(tk) all(tk %in% h), NA)), NA)
      if (any(filled)) next
      for (j in seq_along(ii)) {
        miss <- lapply(toks, function(tk) setdiff(tk, haves[[j]]))
        for (tk in unique(unlist(miss[lengths(miss) > 0L]))) {
          nm <- paste0(key, "|", tk)
          b <- bad[[nm]] %||% list(key = key, token = tk, vars = character(), have = character())
          b$vars <- union(b$vars, rec$variable[ii[j]])
          b$have <- union(b$have, haves[[j]])
          bad[[nm]] <- b
        }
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
