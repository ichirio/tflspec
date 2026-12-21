# The settings `over` over a template's `base`. The `add` lists join (the
# template's first, then the given one) -- the template's own scales stay;
# the rest merges as .merge_map() does
.tpl_plot_over <- function(base, over) {
  # (once: an `over` that already starts with the template's, resolved and
  # saved, then resolved again, is not given them a second time)
  if (length(base$add) && length(over$add) &&
        !identical(utils::head(over$add, length(base$add)), base$add)) {
    over$add <- c(base$add, over$add)
  }
  # (no settings over them: the template's as they are -- a setting it
  # says `!unset`, its processing not done (axis_title_width: no wrap),
  # stays, where .merge_map() would drop it and the design take its default)
  if (!length(over)) return(base)
  out <- .merge_map(base, over)
  # (and a setting the report says `!unset` whose `!unset` the design reads
  # as a value of its own -- axis_title_width: no wrap -- keeps it, where
  # .merge_map() would drop the key and the design take its default width)
  for (k in intersect(.fig_plot_unset_values, names(over))) {
    if (inherits(over[[k]], "tfl_unset")) out[[k]] <- tfl_unset()
  }
  out
}
# The plot settings whose `!unset` is a value the design reads (not "the
# default"): axis_title_width, no wrap
.fig_plot_unset_values <- "axis_title_width"

# ---- forest_hr: the hazard ratio overall and by subgroup, from the ARD -------------

# The figure templates whose program is not `content <- tpl_<name>(df, ...)`:
# `input` the object the call takes; `assemble` the function the program
# calls after the report's own items, on `fig` (the panels side by side)
.tpl_fig_forms <- list(forest_hr = list(input = "ard", assemble = "tpl_forest_layout",
                                        assemble_args = "n_by_arm"))
