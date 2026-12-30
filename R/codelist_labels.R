# ---- code lists' levels and labels for a report's items ---------------------------
# (moved out of tpl_registry.R, tflspec#1340 A1: the series and the report's
# program use them too)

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
# entry of the variable (its text wins, the codes it does not name keep the
# list's labels), the plan_labels() item the template has taking them, else
# an item of its own.
.tpl_labels_items <- function(content, codelists) {
  .page_levels_labelled(.tpl_labels_items0(content, codelists))
}

# The page order a template gives (plan_levels(group1 = page_levels(ard, "SEX"))) names the
# pages by their codes, but the table's pages carry their labels: the order then names them
# by the labels the content gives the variable, or rtfreporter finds none of the values and
# falls back to the alphabet (SR1305)
.page_levels_labelled <- function(content) {
  if (inherits(content, "tfl_r") || !is.list(content)) return(content)
  for (k in seq_along(content)) {
    it <- content[[k]]
    g <- it$args$group1
    if (!inherits(g, "tfl_r")) next
    m <- regmatches(as.character(g), regexec('^page_levels\\(ard, "([^"]+)"\\)$', as.character(g)))[[1L]]
    if (length(m) != 2L) next
    lab <- .bign_labels(content, m[[2L]])
    if (is.null(lab)) next
    txt <- if (inherits(lab, "tfl_r")) as.character(lab) else paste(deparse(lab, width.cutoff = 500L), collapse = "")
    content[[k]]$args$group1 <- tfl_r(sprintf('page_levels(ard, "%s", labels = %s)', m[[2L]], txt))
  }
  content
}

# Where a table's items have their plan_labels(); NA for none
.labels_item_at <- function(content) match("plan_labels", vapply(content, function(it) it$fn %||% "", ""))

.tpl_labels_items0 <- function(content, codelists) {
  if (inherits(content, "tfl_r") || !is.list(content)) return(content)
  dict <- Filter(Negate(is.null), lapply(codelists, .tpl_cl_dict))
  if (!length(dict)) return(content)
  at <- .labels_item_at(content)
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
    } else if (inherits(own, "tfl_r")) {
      # (the template's own R gives the labels; group_n_labels() takes the
      # list's labels in its `labels`: the group's heading is the label with its N)
      m <- regmatches(as.character(own), regexec('^group_n_labels\\(ard, "([^"]+)"\\)$', as.character(own)))[[1L]]
      if (length(m) == 2L) {
        args[[v]] <- tfl_r(sprintf('group_n_labels(ard, "%s", labels = %s)', m[[2L]],
                                   paste(deparse(dict[[v]], width.cutoff = 500L), collapse = "")))
      }
      next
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
