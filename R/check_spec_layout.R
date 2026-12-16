# ============================================================================
#  tfl_check_spec(): a table's columns and cells as the report resolves them
#  (its template's style's cards with its own), before any build
# ----------------------------------------------------------------------------
#  What rtfreporter stops on when it lays the table out, said at the check
#  with its fix, so a draft is told in the same round as its other problems
#  (the AI's API runs of 2026-12-08: drafts that passed the check stopped in
#  the build, the last round, with no round left to fix them).  Errors:
#
#  - plan_columns(widths = ) with no width for a column the table prints:
#    the stub plan_stub() folds the row keys into (`row_label` in the
#    tflspec_v1 styles: a row key is no column of its own then), and each
#    column plan_compare() adds (`.values` is the value columns only);
#  - plan_cells() whose entries name only kinds of row the report's
#    analyses do not make (a continuous table under a style whose cells are
#    `categorical`): no cell would be made.
#
#  Only what the cards say for certain: a stub with no plan_stub(), value
#  columns with no `.values`, cells keyed by a name that may be an ARD
#  context, a table with plan_stat_groups() (its groups are cells of their
#  own) are left to the build.
# ============================================================================

# The kinds of row plan_cells() keys by (rtfreporter: the structural kind,
# read from the rows)
.layout_row_kinds <- c("continuous", "categorical", "hierarchical", "dichotomous", "missing")

.check_layout_rows <- function(ro, id) {
  rows <- list(.check_rows())
  add <- function(item, message) {
    rows[[length(rows) + 1L]] <<- .check_rows(output_id = id, part = "content", item = item,
                                              level = "error", message = message)
  }
  if (!identical(ro$kind %||% "table", "table") || inherits(ro$content, "tfl_r") ||
      !is.list(ro$content)) {
    return(rows[[1L]])
  }
  items <- Filter(function(it) is.list(it) && is.character(it$fn) && length(it$fn) == 1L, ro$content)
  fn_of <- function(it) .schema_fn_name(it$fn)
  # (a card by its role, schema.yml `role:`, SR0925)
  cards <- function(role) Filter(function(it) .card_has_role(fn_of(it), role), items)
  # (a card by its arguments' editor, R/card_roles.R: the roles, the cells)
  edited <- function(editor) Filter(function(it) .card_has_editor(fn_of(it), editor), items)
  last_of <- function(its, arg) {
    v <- NULL
    for (it in its) if (!is.null(it$args[[arg]])) v <- it$args[[arg]]
    v
  }
  last_arg <- function(role, arg) last_of(cards(role), arg)
  dots <- function(it, formals) {
    nm <- names(it$args) %||% character()
    setdiff(nm[nzchar(nm)], formals)
  }

  # ---- the widths: the stub and the compared columns ----
  w <- last_arg("columns", "widths")
  if (is.list(w) && !is.null(names(w))) {
    need <- character()
    from <- character()
    stubs <- cards("stub")
    keys <- character()
    if (length(stubs)) {
      stub <- last_arg("stub", "name") %||% "Characteristic"
      need <- c(need, stub)
      from <- c(from, sprintf("the stub plan_stub() folds the row keys into (plan_stub(name = %s))", stub))
      r <- last_of(edited("roles"), "rows")
      keys <- if (is.list(r) && !is.null(names(r))) names(r) else character()
    }
    for (it in cards("added_columns")) {
      cc <- dots(it, c("by", "position"))
      need <- c(need, cc)
      from <- c(from, rep("a column plan_compare() adds (`.values` is the value columns only)", length(cc)))
    }
    gone <- !(need %in% names(w))
    for (k in which(gone & !duplicated(need))) {
      folded <- if (identical(need[k], need[1L]) && length(stubs)) intersect(keys, names(w)) else character()
      add(paste0("plan_columns(widths$", need[k], ")"), sprintf(paste0(
        "plan_columns(widths = ) has no width for '%s', %s: the build stops (\"The `columns` sheet ",
        "gives widths, but not for: '%s'\"). Give it one: widths: {%s: <width>, ...}%s"),
        need[k], from[k], need[k], need[k],
        if (length(folded)) sprintf(paste0("; the row keys %s are folded into it, no columns of ",
                                           "their own (their widths are not read)"),
                                    paste0("'", folded, "'", collapse = ", ")) else ""))
    }
  }

  # ---- the cells: an entry for the kinds of row the analyses make ----
  cells <- unique(unlist(lapply(edited("cells"), dots, c("stats", "value", "na", "notes"))))
  an <- if (is.list(ro$ard) && !inherits(ro$ard, "tfl_r")) ro$ard$analyses else NULL
  if (length(cells) && all(cells %in% .layout_row_kinds) && !length(cards("stat_groups")) &&
      length(an)) {
    m <- tfl_ard_methods()
    kinds <- character()
    vars <- character()
    for (a in an) {
      if (!is.list(a) || length(a$parent)) next
      k <- .method_key(as.character(a$method %||% ""), m)
      kd <- if (is.na(k)) NA_character_ else m$kind[k]
      if (kd %in% c("continuous", "categorical")) {
        kinds <- c(kinds, kd)
        vars <- c(vars, as.character(unlist(a$variables)))
      }
    }
    kinds <- unique(kinds)
    if (length(kinds) && !any(c(kinds, vars, "default") %in% cells) &&
        !("categorical" %in% kinds && any(c("hierarchical", "dichotomous") %in% cells))) {
      add("plan_cells", sprintf(paste0(
        "the cells (plan_cells: %s, the template's style's with the report's own) have no entry for ",
        "this report's rows, which are %s (%s): no cell would be made, the build stops (\"None of the ",
        "`cells` names matched\"). Write plan_cells: {%s: ...}%s"),
        paste0("`", cells, "`", collapse = ", "), paste(kinds, collapse = " and "),
        paste(utils::head(unique(vars), 6L), collapse = ", "), kinds[1L],
        if (identical(kinds[1L], "continuous")) {
          " -- one text ('{mean:.1f} ({sd:.2f})'), or a row per statistic ({n: '{N}', Mean: '{mean:.1f}', SD: '{sd:.2f}'})"
        } else ""))
    }
  }
  do.call(rbind, rows)
}
