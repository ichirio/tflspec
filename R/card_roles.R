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

# Whether a card's function is one whose arguments the editor edits
.card_has_editor <- function(fn, editor) .card_fn_ok(fn) && fn %in% .card_editor_fns(editor)

# The head of a kind's content: its creators that are no data step
.card_head <- function(kind) setdiff(.tpl_kinds_table()$creators[[kind]], .content_data_steps)

# Whether a card's function is the head of the kind's content
.card_is_head <- function(fn, kind) .card_fn_ok(fn) && fn %in% .card_head(kind)

# Whether a card's function is a data step (it makes the table's data)
.card_is_data_step <- function(fn) .card_fn_ok(fn) && fn %in% .content_data_steps
