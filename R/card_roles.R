# ============================================================================
#  A card by what it is, not by its name (F12, #1180)
# ----------------------------------------------------------------------------
#  Code that reads one card of a content -- the table's roles, its cells,
#  its digits, its header lines, the data step, the plan's head -- finds it
#  by what the definitions say of the card, so a function is named in one
#  place only:
#    - the editor of its arguments (inst/spec/schema.yml `editor:`, the
#      closed list .arg_editors): `roles` table_plan(), `cells`
#      plan_cells(), `digits` plan_digits(), `levels` plan_levels(),
#      `header_lines` plan_col_header(), `sort_keys` plan_sort();
#    - the function's `role:` (inst/spec/schema.yml, the closed list
#      .card_roles): `labels` plan_labels(), `total` plan_total(), `stub`
#      plan_stub(), `added_columns` plan_compare(), `columns`
#      plan_columns(), `stat_groups` plan_stat_groups(), `row_groups`
#      plan_row_group(), `hide` plan_hide(), `append` plan_append(),
#      `style` plan_style(), `row_pages` plan_paginate_rows() and
#      plan_paginate_group();
#    - a kind's creators (inst/spec/kinds.yml `creators:`): the data step
#      (.content_data_steps, normalize_ard()) and the head, the creator
#      that makes the plan (a table's table_plan(), a listing's
#      plan_listing()).
#  A card's function is compared as it is written (`rtfreporter::x` is
#  not `x`): a caller that reads the bare name passes .schema_fn_name().
# ============================================================================

.card_cache <- new.env(parent = emptyenv())

# one function's name, as a card writes it
.card_fn_ok <- function(fn) is.character(fn) && length(fn) == 1L && !is.na(fn)

# The schema's functions an argument (or `...`) of which takes the editor
.card_editor_fns <- function(editor) {
  if (is.null(.card_cache$editors)) {
    s <- .schema_all(figure = FALSE)
    m <- list()
    for (fn in names(s)) {
      e <- s[[fn]]
      if (!is.list(e)) next
      ed <- c(if (is.list(e$dots)) e$dots$editor,
              unlist(lapply(e$args, function(a) if (is.list(a)) a$editor), use.names = FALSE))
      for (x in unique(as.character(ed))) m[[x]] <- c(m[[x]], fn)
    }
    .card_cache$editors <- m
  }
  .card_cache$editors[[editor]] %||% character()
}

# The closed list of a card's roles (schema.yml `role:`, SR0925)
.card_roles <- c("labels", "total", "stub", "added_columns", "columns", "stat_groups",
                 "row_groups", "hide", "append", "style", "row_pages")

# The schema's functions of a role; a role not in .card_roles stops,
# naming the function and the words it takes (SR0926)
.card_role_fns <- function(role) {
  if (is.null(.card_cache$roles)) {
    s <- .schema_all(figure = FALSE)
    m <- list()
    for (fn in names(s)) {
      r <- if (is.list(s[[fn]])) s[[fn]]$role
      if (is.null(r)) next
      if (!(is.character(r) && length(r) == 1L && r %in% .card_roles)) {
        stop(sprintf("schema.yml: function `%s`: role %s is not one of %s.", fn,
                     encodeString(paste(as.character(r), collapse = ", "), quote = "\""),
                     paste(.card_roles, collapse = ", ")), call. = FALSE)
      }
      m[[r]] <- c(m[[r]], fn)
    }
    .card_cache$roles <- m
  }
  .card_cache$roles[[role]] %||% character()
}

# Whether a card's function has the role
.card_has_role <- function(fn, role) .card_fn_ok(fn) && fn %in% .card_role_fns(role)

# Whether a card's function is one whose arguments the editor edits
.card_has_editor <- function(fn, editor) .card_fn_ok(fn) && fn %in% .card_editor_fns(editor)

# The head of a kind's content: its creators that are no data step
.card_head <- function(kind) setdiff(.tpl_kinds_table()$creators[[kind]], .content_data_steps)

# Whether a card's function is the head of the kind's content
.card_is_head <- function(fn, kind) .card_fn_ok(fn) && fn %in% .card_head(kind)

# Whether a card's function is a data step (it makes the table's data)
.card_is_data_step <- function(fn) .card_fn_ok(fn) && fn %in% .content_data_steps

# How a report's card meets the same card below it (schema.yml `merge:`,
# SR0934): "stack" (added after), "dots" (`...` by name), "args" (argument
# by argument) or "whole" (replaced).  Unset: "dots" for an rtfreporter
# function whose `...` is named, "args" for another rtfreporter function,
# "whole" for the rest (a figure's calls, a study's own function)
.card_merges <- c("stack", "dots", "args", "whole")

.card_merge <- function(fn) {
  if (!.card_fn_ok(fn)) return("whole")
  m <- .card_merge_map()
  if (fn %in% names(m)) m[[fn]] else "whole"
}

# The schema's functions that merge so
.card_merge_fns <- function(merge) {
  m <- .card_merge_map()
  names(m)[m == merge]
}

# Every schema function's merge; a `merge:` not in .card_merges stops,
# naming the function and the words it takes (SR0942)
.card_merge_map <- function() {
  if (is.null(.card_cache$merges)) {
    s <- .schema_all(figure = FALSE)
    m <- character()
    for (fn in names(s)) {
      e <- s[[fn]]
      if (!is.list(e)) next
      k <- e$merge
      if (!is.null(k) && !(is.character(k) && length(k) == 1L && k %in% .card_merges)) {
        stop(sprintf("schema.yml: function `%s`: merge %s is not one of %s.", fn,
                     encodeString(paste(as.character(k), collapse = ", "), quote = "\""),
                     paste(.card_merges, collapse = ", ")), call. = FALSE)
      }
      m[[fn]] <- if (!is.null(k)) k
                 else if (!identical(e$package, "rtfreporter")) "whole"
                 else if (is.list(e$dots) && identical(e$dots$style, "named")) "dots"
                 else "args"
    }
    .card_cache$merges <- m
  }
  .card_cache$merges
}
