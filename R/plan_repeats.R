# ---- a table's verb called twice: one call -------------------------------------
#
# A table needs each plan verb once.  A content read with a verb twice is
# put together as rtfreporter puts the two layers together (.plan_merge():
# a later layer wins argument by argument, plan_labels / plan_levels /
# plan_cells ... key by key -- their keys are the call's arguments), so
# the program and the sheets say one call; a message says it was done.
# plan_hide()'s columns add up.  Verbs whose calls add up as layers of
# their own (each filter, comparison, cell style, step after; titles or
# footnotes of other pages) are left as they are.  A figure's content is
# not touched: there a function called many times is the rule.
#
# A report SPEC file's own cards are not put together: a verb that does not
# stack (not `merge: stack` in schema.yml, .card_merge(), nor kept or added up
# here) written in two cards of one file stops, naming the verb and the
# file (PRINCIPLES 11-10, 1.13 / 1.32).  What is put together is a template
# report's: its template's items and the cards appended after them
# (tfl_template_resolve(), no file), where a later card overrides by
# argument (11-09, 1.4).

# the verbs whose second call is a layer of its own (not merged)
.plan_repeat_kept <- c("plan_filter", "plan_compare", "plan_stat_groups", "plan_cell_style",
                       "plan_after", "plan_titles", "plan_footnotes")
# the verbs whose arguments add up (their values put together)
.plan_repeat_add <- c("plan_hide")

# `file`: the report SPEC file the items are the own cards of (NULL: a
# template report's items, put together).  `quiet`: the folded report's
# items (tfl_resolve_output()), where a report's card over its style's or
# template's card of the same verb is the override itself (canon 1.4: an
# appended card, last wins by argument) -- put together, no message; the
# message is for one definition that writes a verb twice (its file read).
# `own`: the items are a report file's own cards, read (not the fold's): a card
# that carries `when:`, an `id:` or `!unset` is kept as it is
.plan_merge_repeats <- function(items, id = NA_character_, file = NULL, quiet = FALSE, own = FALSE) {
  if (!is.list(items) || inherits(items, "tfl_r") || length(items) < 2L) return(items)
  fns <- vapply(items, function(it) if (inherits(it, "tfl_item")) it$fn else "", "")
  # (a verb that stacks is a layer of its own each call -- each part of
  # plan_append() -- unless its arguments add up; `merge: stack`)
  stack <- .card_merge_fns("stack")
  kept <- c(.plan_repeat_kept, setdiff(stack, .plan_repeat_add))
  repeated <- function(fns) unique(fns[duplicated(fns) & nzchar(fns) & !fns %in% kept &
                                          grepl("^(plan_|table_plan$)", fns)])
  rep <- repeated(fns)
  if (!length(rep)) return(items)
  bad <- setdiff(rep, c(.plan_repeat_add, stack))
  if (!is.null(file) && length(bad)) {
    stop(sprintf(paste0("tfl_read_output(): %s (%s): %s in more than one card; a report SPEC ",
                        "writes a verb that does not stack once -- put its arguments in one card."),
                 if (is.na(id)) "content" else id, file, paste0(bad, "()", collapse = ", ")),
         call. = FALSE)
  }
  # (a card with `when:`, an `id:` or `!unset` is put together with none: it is
  # placed, or placed over / taking away its template's card of its id, by the
  # fold (.tr_when_apply(), .cards_over()); folded into the first card of its
  # verb it would lose its own condition, id or `!unset`)
  if (own) {
    carries <- vapply(items, function(it) {
      inherits(it, "tfl_item") && (!is.null(it[["when"]]) || !is.null(it[["id"]]) || isTRUE(it[["unset"]]))
    }, NA)
    fns[carries] <- ""
  }
  rep <- repeated(fns)
  if (!length(rep)) return(items)
  drop <- integer()
  for (fn in rep) {
    at <- which(fns == fn)
    first <- items[[at[1L]]]
    for (j in at[-1L]) {
      a <- items[[j]]$args
      if (fn %in% .plan_repeat_add) {
        # (the same argument: its values together, each once)
        for (k in names(a)) {
          v <- unique(c(unlist(first$args[[k]]), unlist(a[[k]])))
          first$args[[k]] <- if (is.list(a[[k]]) || is.list(first$args[[k]])) as.list(v) else v
        }
      } else {
        # (a later card's `~` is not written: the earlier's value stays, L463;
        # one argument of a pair that cannot be together, plan_col_header's
        # header and lines, takes the earlier's other away: one call, one
        # structural argument)
        given <- a[!vapply(a, is.null, NA)]
        first$args <- .drop_alternatives(fn, first$args, given)
        for (k in names(a)) if (!is.null(a[[k]])) first$args[k] <- list(a[[k]])
      }
    }
    items[[at[1L]]] <- first
    drop <- c(drop, at[-1L])
  }
  if (!quiet) message(sprintf("%s: %s called more than once; put together in one call, a later one's arguments winning%s.",
                  if (is.na(id)) "content" else id, paste0(rep, "()", collapse = ", "),
                  if (any(rep %in% .plan_repeat_add)) " (plan_hide()'s columns added up)" else ""))
  items[-drop]
}
