# plan_levels() where the ARD already says it (the owner, 2026-10-18): a
# report's code lists are applied when its ARD is made (set_levels() in the
# ARD program: each listed column a factor in its list's order, its levels
# the list's codes -- the labels are plan_labels()'), and cards keeps a
# factor's order in the ARD, which
# normalize_ard() keeps in the table.  So a plan_levels() entry that says
# a code list again, or the variables in the ARD's own order, says nothing
# the table does not already have: the program leaves it out, and so does
# the run (the two read one list, .content_table_pipeline()).
#
# An analysis that is not cards' (cardx's survfit names the arms from the
# strata, in their alphabetical order) gets relevel_ard() in the ARD
# program, so a column with a code list is in the list's order whatever
# made it.  Kept: an entry that differs from the code list (a report's own
# order), a key no analysis of the report reads (a column the plan makes),
# the variables' order when an analysis is not cards', and everything of a
# report whose data steps make its data or whose ARD the report does not
# define.

# Does an analysis's ARD keep its data's factor order?  cards' functions do;
# a cardx one, a study's own or code is not known to.  `keys`, the series'
# methods: read once by a caller that asks for many analyses (a review
# asks for every report's rows, tflplanner#1207)
.ard_keeps_order <- function(a, keys = NULL) {
  m <- a$method %||% ""
  # (a row with no method, a model the program makes: no ARD to put in order)
  if (length(m) != 1L || is.na(m)) return(TRUE)
  # (the series' methods looked up once a call, R/call_once.R: each
  # analysis looked for the series' folder again, tflspec#1392)
  if (is.null(keys)) keys <- .once("series_part", list("methods", .call_once_options()),
                                   function() .series_part("methods"))
  k <- .method_key(m, keys)
  call <- if (is.na(k)) m else keys$call[k]
  startsWith(call, "cards::") || identical(.method_form(keys, k, call), "subjects")
}

# A code list's values as the ARD has them: its codes; a list of the values
# themselves (no labels) as it is
.cl_values <- function(cl) {
  if (is.character(cl)) return(if (is.null(names(cl))) unname(cl) else names(cl))
  vapply(cl, function(r) as.character(r$value), "")
}

# A report whose data part makes its data (the program's, attr "data_made"):
# the ARD's order (its code lists, applied when it is made) is not known to
# reach `data`, so its plan says each of the report's code lists, in the
# report's order, that its plan_levels() does not -- as its sheets' plan
# did (their levels).  One plan_levels(): the report's, else a new one in
# the schema's order (before the first verb ranked after it).
.levels_from_codelists <- function(content, codelists) {
  if (!length(codelists) || inherits(content, "tfl_r") || !length(content)) return(content)
  fns <- vapply(content, function(it) .schema_fn_name(it$fn), "")
  i <- match("plan_levels", fns)
  said <- if (!is.na(i)) names(content[[i]]$args) else character()
  add <- setdiff(names(codelists), c(said, "variable"))
  if (!length(add)) return(content)
  vals <- stats::setNames(lapply(add, function(k) .cl_values(codelists[[k]])), add)
  if (!is.na(i)) {
    content[[i]]$args <- c(content[[i]]$args, vals)
    return(content)
  }
  rank <- function(fn) as.numeric(tryCatch(tfl_schema(fn)$rank, error = function(e) NULL) %||% 1000)
  later <- which(vapply(fns, rank, 0) > rank("plan_levels"))
  at <- later[later > 1L][1L]
  if (is.na(at)) at <- length(content) + 1L
  it <- tfl_item("plan_levels", vals)
  it["from"] <- list(NULL)
  append(content, list(it), after = at - 1L)
}

# `keys`: only these keys may go (NULL: any); `variables = FALSE`: the
# variables' order stays (a report's own items, written back to its sheets)
.levels_prune <- function(content, output, keys = NULL, variables = TRUE) {
  ard <- output$ard
  # (a report whose data steps make its data, here or in its program's data
  # part -- attr "data_made" -- keeps them all)
  if (inherits(content, "tfl_r") || !length(ard$analyses) || length(.content_r_steps(output)) ||
      isTRUE(attr(output, "data_made"))) {
    return(content)
  }
  an <- ard$analyses
  ids <- vapply(an, function(a) a$id %||% NA_character_, "")
  reads <- function(a) unique(c(a$by, a$strata, a$variables))
  # (the series' methods read once, when a row has a method)
  mk <- NULL
  keeps <- vapply(an, function(a) {
    m <- a$method %||% ""
    if (length(m) != 1L || is.na(m)) return(TRUE)
    .ard_keeps_order(a, keys = mk %||% (mk <<- .series_part("methods")))
  }, NA)
  # the rows' variables in the ARD's order: those of the analyses by a
  # group (a parent's group too: ard_stack()'s children), not the column
  # key's own count
  grouped <- vapply(an, function(a) {
    p <- a$parent
    length(a$by) > 0L || (!is.null(p) && length(an[[match(p, ids)]]$by %||% NULL) > 0L)
  }, NA)
  ard_vars <- unique(unlist(lapply(an[grouped], `[[`, "variables")))
  out <- list()
  for (it in content) {
    if (!identical(.schema_fn_name(it$fn), "plan_levels")) {
      out <- c(out, list(it))
      next
    }
    a <- it$args
    named_order <- function(x) {
      nm <- names(unlist(x))
      !is.null(nm) && any(!is.na(nm) & nzchar(nm))
    }
    for (k in setdiff(names(a), c("variable", ".drop_empty"))) {
      if (!is.null(keys) && !k %in% keys) next
      # (a named order gives its values' text: a change the ARD does not say)
      if (named_order(a[[k]])) next
      by_k <- vapply(an, function(x) k %in% reads(x), NA)
      cl <- output$codelists[[k]]
      if (any(by_k) && !is.null(cl) && !inherits(a[[k]], "tfl_r") &&
          identical(unname(as.character(unlist(a[[k]]))), .cl_values(cl))) {
        a[[k]] <- NULL
      }
    }
    v <- a$variable
    if (isTRUE(variables) && !is.null(v) && all(keeps) && !named_order(v)) {
      v <- as.character(unlist(v))
      if (length(v) <= length(ard_vars) && identical(v, ard_vars[seq_along(v)])) a$variable <- NULL
    }
    if (!length(a)) next
    it$args <- a
    out <- c(out, list(it))
  }
  out
}

# The sheets' path (tfl_table_code()) leaves out the same: its report's
# analyses from the ARD definition, its code lists from the table spec's
# `codelists` -- so a workbook's table and its YAML file write one
# program.  Nothing without the ARD definition (as a report whose ARD the
# report does not define).
# `own`: a report's own items (.plan_content_from_sheets(own = TRUE)):
# only the orders its code lists give go (a `levels` cell and the variables'
# `order` are what the report says, and stay).
#
# A reference's rows (a `list` cell) are the study's list's
# (.cl_rows_from_study(), `study_cl`: the study's lists when known, the
# `study_codelists` attribute tfl_yaml_from_sheets() puts on the table
# sheets); a list or code the study has not got stops a program
# (tfl_table_code()), and is left out when the sheets are read back
# (`own`: the conversion, which keeps the cell).
.levels_prune_sheets <- function(items, sp, ard_spec, output_id, own = FALSE,
                                 study_cl = attr(sp, "study_codelists")) {
  if (is.null(ard_spec) || length(output_id) != 1L || is.na(output_id)) return(items)
  an <- ard_spec$analyses
  an <- an[!is.na(an$output_id) & an$output_id %in% output_id, , drop = FALSE]
  if (!nrow(an)) return(items)
  cell <- function(col, i) {
    v <- an[[col]]
    if (is.null(v) || is.na(v[i])) NULL else v[i]
  }
  analyses <- lapply(seq_len(nrow(an)), function(i) {
    list(id = an$analysis_id[i], method = cell("method", i) %||% "",
         by = .split_bar(cell("by", i)), strata = .split_bar(cell("strata", i)),
         variables = .split_bar(cell("variables", i)), parent = cell("parent", i))
  })
  cl <- sp$codelists
  if (!is.null(cl) && nrow(cl)) {
    cl <- cl[!is.na(cl$output_id) & cl$output_id %in% output_id, , drop = FALSE]
    cl <- .cl_rows_from_study(cl, study_cl, "tfl_table_code()", if (isTRUE(own)) "drop" else "stop")
  }
  output <- list(ard = list(analyses = analyses),
                 codelists = if (!is.null(cl) && nrow(cl)) .conv_codelists(cl, refs = FALSE))
  if (!isTRUE(own)) return(.levels_prune(items, output))
  v <- sp$variables
  said <- if (!is.null(v$levels)) unique(v$variable[!is.na(v$levels) & nzchar(trimws(v$levels))])
  .levels_prune(items, output, keys = setdiff(names(output$codelists), said), variables = FALSE)
}
