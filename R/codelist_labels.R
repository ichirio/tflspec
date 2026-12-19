# ---- code lists' levels and labels for a report's items ---------------------------
# (moved out of tpl_registry.R, tflspec#1340 A1: the series and the report's
# program use them too)

# A code list's codes in its order, as the ARD holds them: from a report's
# code lists as the YAML holds them (rows of value / label), or from a list
# of the values themselves (`list(TRT01A = c("Drug X", "Control"))`, what a
# program passes to tpl_*()); a vector named by its codes (`c(F = "Female")`)
# is its names.
.tpl_levels <- function(vars, codelists) {
  out <- list()
  for (v in intersect(names(codelists), vars)) {
    cl <- codelists[[v]]
    out[[v]] <- if (is.character(cl)) {
      if (is.null(names(cl))) unname(cl) else names(cl)
    } else vapply(cl, function(r) as.character(r$value), "")
  }
  out
}

# A code list's labels by code, `c(F = "Female", M = "Male")` (a code with no
# label is its own); NULL for a list that has none: the table's text of the
# codes the ARD holds, which plan_labels() applies.
.tpl_cl_dict <- function(cl) {
  if (is.character(cl)) {
    return(if (is.null(names(cl))) NULL else stats::setNames(unname(cl), names(cl)))
  }
  val <- vapply(cl, function(r) as.character(r$value), "")
  lab <- vapply(cl, function(r) as.character(r$label %||% NA_character_), "")
  lab[!is.na(lab) & !nzchar(trimws(lab))] <- NA
  if (all(is.na(lab))) return(NULL)
  stats::setNames(ifelse(is.na(lab), val, lab), val)
}

# A template's items with the code lists' labels in one plan_labels(): an
# entry a variable, `SEX = c(F = "Female")`, joined to the template's own
# entry of the variable (its text wins), the plan_labels() item the template
# has taking them, else an item of its own.  `covered`: a variable whose
# entry says one of its codes already is left as it is (items made from the
# sheets have it, narrowed).
.tpl_labels_items <- function(content, codelists, covered = FALSE) {
  if (inherits(content, "tfl_r") || !is.list(content)) return(content)
  dict <- Filter(Negate(is.null), lapply(codelists, .tpl_cl_dict))
  if (covered && length(dict)) {
    have <- function(v) {
      for (it in content) {
        if (!identical(it$fn, "plan_labels")) next
        own <- unlist(it$args[[v]])
        if (any(names(own) %in% names(dict[[v]]))) return(TRUE)
      }
      FALSE
    }
    dict <- dict[!vapply(names(dict), have, NA)]
  }
  if (!length(dict)) return(content)
  fn <- vapply(content, function(it) it$fn, "")
  at <- match("plan_labels", fn)
  if (is.na(at)) return(.insert_by_rank(content, tfl_item("plan_labels", dict)))
  args <- content[[at]]$args
  # (a code list's entry the item has not got: after the headings, before
  # the item's own entries -- the order the sheets write them in, tflspec#856)
  after <- if (identical(names(args)[1L], "variable")) 1L else length(args)
  for (v in names(dict)) {
    own <- args[[v]]
    if (is.null(own)) {
      args <- append(args, stats::setNames(list(dict[[v]]), v), after = after)
      after <- after + 1L
    } else if (is.character(own) || (is.list(own) && all(vapply(own, is.character, NA)))) {
      # (the text it has wins; the form it has stays)
      # (one unnamed text is the variable's own heading: keyed by its name)
      own <- if (is.null(names(unlist(own)))) stats::setNames(unlist(own), v) else own
      joined <- c(unlist(own), dict[[v]][!names(dict[[v]]) %in% names(own)])
      args[[v]] <- if (is.list(own)) as.list(joined) else joined
    }
  }
  content[[at]]$args <- args
  content
}
