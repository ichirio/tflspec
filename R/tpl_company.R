# A template's parameters a report gives: those marked hidden left out
.tpl_shown <- function(params) Filter(function(p) !isTRUE(p$hidden), params)

# ---- the look ------------------------------------------------------------------

# The look: the verbs (and of a verb, its arguments) the study's styles and
# defaults say.  An item of them from a template (a parameter's default, or
# the template's own) sits under the study's layers.  NULL: any of the
# verb's arguments.  (The stub's `vars` and `name` are the table's
# keys and the column the header names: its shape.  A listing's column
# widths are its columns' definition, decided 10/18: plan_listing()'s
# `cols` is not the look.)
.tpl_look <- list(
  plan_style = NULL, plan_blanks = NULL, plan_columns = NULL, plan_digits = NULL,
  plan_cell_style = NULL, plan_stub = c("indent", "before", "group_summary"),
  plan_paginate_rows = "max_rows", plan_listing = "type")

# The arguments of a look verb that say the shape: an item with one of them
# is the shape, over the study's layers.  plan_stub(vars =) names the stub's
# columns -- the study's plan_stub(name, before) must not take them away.
.tpl_shape_keys <- list(plan_stub = "vars")

# An item of the look: a look verb with none of its shape keys.  (The blank
# row between a table's parts -- pk_conc's listing and its summary -- is
# the table's shape: the study's plan_blanks() between groups must not take
# it away.)
.tpl_is_look <- function(it) {
  it$fn %in% names(.tpl_look) && !any(names(it$args) %in% .tpl_shape_keys[[it$fn]]) &&
    !identical(it$args$where, "between_parts")
}
