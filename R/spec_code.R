# ============================================================================
#  A table or report definition -> the R code that makes it
# ----------------------------------------------------------------------------
#  tfl_table_plan() and tfl_report() turn a definition workbook into an
#  object.  tfl_table_code() and tfl_report_code() write the same thing as
#  a program: the plan_*() verbs (tables) and the rtfreporter calls
#  (reports) the workbook stands for.
#
#  Both halves come from ONE list of steps, so the object and the program
#  cannot disagree: a step is a call -- a function and its arguments, as
#  values -- which .spec_eval() runs and .spec_code() writes out.
#  .plan_spec_steps() says which verbs a table definition is;
#  .report_spec_steps() which rtfreporter calls a report definition is.
# ============================================================================

# a call to write or to run: `fun` and its arguments (values, or calls /
# symbols of their own)
.spec_call <- function(fun, ...) {
  a <- list(...)
  a <- a[!vapply(a, is.null, logical(1L))]
  structure(list(fun = fun, args = a), class = "tfl_spec_call")
}

# a name in the program (`doc`, `plan`): its value comes from `env` when run
.spec_sym <- function(name) structure(list(name = name), class = "tfl_spec_sym")

# an R expression written in a workbook (`tables$keep_where`): as it is in
# the program, the language object when run (plan_filter() reads it unevaluated)
.spec_expr <- function(text) structure(list(text = text), class = "tfl_spec_expr")

# a one-sided formula written in a workbook (`where` of a cell style):
# `~ <text>` in the program, a formula when run
.spec_formula <- function(text) {
  structure(list(text = text), class = "tfl_spec_formula")
}

# A function a step names: tflspec's own, else rtfreporter's (the plan
# verbs, rtf_document() and friends).
.spec_fun <- function(name) {
  if (grepl("::", name, fixed = TRUE)) {
    return(getExportedValue(sub("::.*$", "", name), sub("^.*::", "", name)))
  }
  if (exists(name, envir = asNamespace("tflspec"), inherits = FALSE)) {
    return(get(name, envir = asNamespace("tflspec"), mode = "function"))
  }
  # (a series' own function, defined for a run in the session)
  senv <- .ctx("series_env")
  if (is.environment(senv) && exists(name, envir = senv, mode = "function", inherits = FALSE)) {
    return(get(name, envir = senv, mode = "function", inherits = FALSE))
  }
  get(name, envir = asNamespace("rtfreporter"), mode = "function")
}

.spec_eval <- function(x, env) {
  if (inherits(x, "tfl_spec_sym")) return(get(x$name, envir = env))
  if (inherits(x, "tfl_spec_expr")) return(str2lang(x$text))
  if (inherits(x, "tfl_spec_formula")) {
    # over the table's columns, with base R (the program's own objects
    # are its code's, tfl_table_code())
    return(stats::as.formula(paste("~", x$text), env = globalenv()))
  }
  if (inherits(x, "tfl_spec_call")) {
    return(.spec_apply(.spec_fun(x$fun), x$args, env = env))
  }
  if (is.list(x) && !is.object(x)) {
    return(lapply(x, .spec_eval, env = env))
  }
  x
}

# A step run: `f` on its arguments (`first`, the plan or the data, before
# them), each .spec_eval()'d.  The call is evaluated in .spec_run_env(), so
# an R value among them (`!r rtf_border(top = "single")`, a language object
# here) runs as the program runs it.  The one way every argument of every
# verb is run: tfl_table_plan() (the app's preview), tfl_content_run(), a
# call inside a value.  `call_env`: where the arguments' R is evaluated, when
# it is not .spec_run_env() (.spec_ard_env()).
.spec_apply <- function(f, args, first = NULL, env = emptyenv(), call_env = NULL) {
  a <- lapply(args, .spec_eval, env = env)
  if (!is.null(first)) a <- c(list(first), a)
  do.call(f, a, envir = call_env %||% .spec_run_env())
}

# A step's argument that is R and reads the table's ARD (`when =
# records_none(ard)` of plan_empty()) or its data (`plan_levels(PARAMCD =
# listed_levels(data$PARAMCD))`) is run as the program runs it: the data as
# `ard` and `data`, the study helpers (tfl_helpers_code()) in reach.  Made only for a
# step with such an argument; NULL for the others.  Why t_summary needs it:
# the other tables' plan_empty() has no `when` and takes rtfreporter's "auto"
# (no body row, or the ARD's overall row 0), which rtfreporter judges itself.
# t_summary has no overall row, so "auto" cannot see that no subject has a
# record (3-1-13-2), and rtfreporter does not know ANY_RECORD; the way it
# offers is `when =` TRUE or FALSE, the caller's judgment (SR1301:
# `!r records_none(ard)`).
.spec_ard_env <- function(cl, data) {
  reads_ard <- function(a) {
    inherits(a, "tfl_spec_expr") &&
      any(c("ard", "data") %in% tryCatch(all.vars(parse(text = a$text)), error = function(e) character()))
  }
  if (!any(vapply(cl$args, reads_ard, NA))) return(NULL)
  e <- new.env(parent = .spec_run_env())
  eval(parse(text = tfl_helpers_code()), e)
  assign("ard", data, envir = e)
  assign("data", data, envir = e)
  e
}

# Where a step's R is evaluated: with rtfreporter's and tflspec's exports in
# reach -- the program attaches rtfreporter and writes their functions
# bare (.schema_call_fun()) -- over the global environment, not tflspec's
# namespace (where rtfreporter's functions are not found).  Made once for
# the namespaces loaded.
.spec_run_cache <- new.env(parent = emptyenv())
.spec_run_env <- function() {
  ns <- lapply(c("tflspec", "rtfreporter"), asNamespace)
  if (!is.null(.spec_run_cache$env) && identical(.spec_run_cache$ns, ns)) {
    return(.spec_run_cache$env)
  }
  e <- globalenv()
  for (n in ns) {
    x <- mget(getNamespaceExports(n), envir = n, inherits = TRUE, ifnotfound = list(NULL))
    e <- list2env(Filter(Negate(is.null), x), parent = e)
  }
  .spec_run_cache$ns <- ns
  .spec_run_cache$env <- e
  e
}

# an argument name as it can be written: bare, or quoted
.spec_name <- function(n) {
  if (!nzchar(n)) return("")
  if (identical(make.names(n), n)) n else q(n)
}

# ---- writing a value as R --------------------------------------------------

# One line when it fits in `width` at this `indent`; otherwise one element a
# line, indented.  Values read back as what they were (checked by the
# tests: the written program makes the same pages).
.spec_code <- function(x, indent = 0L, width = 80L) {
  tb <- .spec_tribble(x, indent)
  if (!is.null(tb)) return(tb)
  one <- .spec_code_line(x)
  if (nchar(one) + indent <= width) return(one)
  parts <- .spec_parts(x)
  if (is.null(parts)) return(one)
  pad <- strrep(" ", indent + 2L)
  el <- vapply(seq_along(parts$items), function(i) {
    nm <- parts$names[i]
    v <- .spec_code(parts$items[[i]], indent + 2L, width)
    paste0(pad, if (nzchar(nm)) paste0(.spec_name(nm), " = "), v)
  }, "")
  paste0(parts$open, "(\n", paste(el, collapse = ",\n"), "\n",
         strrep(" ", indent), ")")
}

# A data frame of a few columns as a person writes a grid: tribble() rows,
# the columns aligned -- when the program attaches dplyr (which exports
# it); else NULL (data.frame(), a column an argument)
.spec_tribble <- function(x, indent = 0L) {
  if (!is.data.frame(x) || !nrow(x) || !"dplyr" %in% .attached()) return(NULL)
  if (!all(vapply(x, function(v) is.atomic(v) && is.null(dim(v)), NA))) return(NULL)
  if (!identical(make.names(names(x)), names(x))) return(NULL)
  cells <- rbind(paste0("~", names(x)), matrix(vapply(x, function(v) {
    out <- vapply(as.list(v), .spec_code_line, "")
    if (!all(is.na(v))) out[is.na(v)] <- "NA"
    out
  }, character(nrow(x))), nrow = nrow(x)))
  w <- apply(cells, 2L, function(col) max(nchar(col)))
  pad <- strrep(" ", indent + 2L)
  rows <- vapply(seq_len(nrow(cells)), function(i) {
    cl <- vapply(seq_along(w), function(j)
      if (j < length(w)) formatC(paste0(cells[i, j], ","), width = -(w[j] + 1L))
      else paste0(cells[i, j], if (i < nrow(cells)) ","), "")
    paste0(pad, sub(" +$", "", paste(cl, collapse = " ")))
  }, "")
  paste0("tribble(\n", paste(rows, collapse = "\n"), "\n", strrep(" ", indent), ")")
}

# the head and the elements of a value that can be written over lines
.spec_parts <- function(x) {
  nm <- function(v) names(v) %||% rep("", length(v))
  if (inherits(x, "tfl_spec_call")) {
    return(list(open = x$fun, items = x$args, names = nm(x$args)))
  }
  if (inherits(x, "cell_rows")) {
    v <- unclass(x)
    return(list(open = "cell_rows", items = v, names = nm(v)))
  }
  if (is.data.frame(x)) {
    # check.names = FALSE only when a name needs it
    v <- c(as.list(x), if (!identical(make.names(names(x)), names(x)))
      list(check.names = FALSE))
    return(list(open = "data.frame", items = v, names = nm(v)))
  }
  if (is.list(x) && !is.object(x)) {
    return(list(open = "list", items = x, names = nm(x)))
  }
  if (is.atomic(x) && length(x) > 1L &&
      !length(setdiff(names(attributes(x)), "names"))) {
    v <- as.list(x)
    return(list(open = "c", items = v, names = nm(x)))
  }
  NULL
}

.spec_code_line <- function(x) {
  # (a tfl_r is its text, never a deparsed structure())
  if (inherits(x, "tfl_r")) return(paste(as.character(unclass(x)), collapse = " "))
  # (an `!unset` argument of a template's call: the marker is needed there,
  # leaving the argument out would bring the template's default back)
  if (inherits(x, "tfl_unset")) return("tflspec::tfl_unset()")
  if (inherits(x, "tfl_spec_sym")) return(x$name)
  if (inherits(x, "tfl_spec_expr")) return(x$text)
  if (inherits(x, "tfl_spec_formula")) return(paste("~", x$text))
  p <- .spec_parts(x)
  if (!is.null(p) && !(is.atomic(x) && !is.list(x))) {
    el <- vapply(seq_along(p$items), function(i)
      paste0(if (nzchar(p$names[i])) paste0(.spec_name(p$names[i]), " = "),
             .spec_code_line(p$items[[i]])), "")
    return(paste0(p$open, "(", paste(el, collapse = ", "), ")"))
  }
  # whole numbers as a person writes them: c(0, -1), not 0:-1 or c(0L, -1L)
  if (is.integer(x) && length(x) > 1L && is.null(names(x)) && !anyNA(x)) {
    return(paste0("c(", paste(x, collapse = ", "), ")"))
  }
  if (is.integer(x) && length(x) == 1L && is.null(names(x)) && !is.na(x)) {
    return(as.character(x))
  }
  paste(deparse(x, width.cutoff = 500L,
                control = c("keepNA", "keepInteger", "niceNames",
                            "showAttributes")),
        collapse = " ")
}

# a call, on one line when it fits after `indent` characters
# `lead`: the columns the line has besides the call (the name it is
# assigned to, a pipe's indent and its " |>")
.spec_call_code <- function(cl, indent = 2L, lead = indent) {
  one <- .spec_code_line(cl)
  if (nchar(one) + lead <= 80L) return(one)
  .spec_code(cl, indent)
}

# ---- tables ----------------------------------------------------------------

# The roles a table definition gives table_plan() (its `tables` sheet):
# which column goes across, which go down, which carries the row text.
# Everything else on that sheet is a layer, said by the verb it belongs to.
.plan_role_names <- c("cols", "rows", "label", "stat", "show_keys")
.plan_spec_roles <- function(sp) {
  sa <- .ard_spec_table_args(sp)
  sa[intersect(.plan_role_names, names(sa))]
}

# The outer row key of a table's roles: the first of `rows`, by the column
# name the plan gives it (`Analyte = ANALYTE`: "Analyte"); NULL when the
# table has no rows
.spec_outer_row_key <- function(roles) {
  r <- roles[["rows"]]
  if (!length(r)) return(NULL)
  nm <- names(r)
  if (!is.null(nm) && nzchar(nm[1L])) nm[1L] else as.character(unlist(r[1L]))[1L]
}

# Digits as plan_digits() takes them: numbers when every entry is a count
# of decimals, text when any is "<k>s" (significant digits).
.spec_digit_values <- function(x) {
  n <- suppressWarnings(as.integer(x))
  if (!anyNA(n)) n else as.character(x)
}

# plan_levels()'s names in one order, whatever the sheets' rows: the
# variables' order (`variable`), the column keys, the row keys and a
# stack's, then the categorical variables -- each group as the roles name it
.spec_levels_order <- function(lv, roles, sp) {
  if (length(lv) < 2L) return(lv)
  flat <- function(x) {
    x <- unlist(x)
    if (is.null(x)) return(character())
    c(rbind(names(x) %||% rep("", length(x)), unname(x)))
  }
  keys <- unique(c("variable", flat(roles[["cols"]]), flat(roles[["rows"]]),
                   .ard_spec_plan_cols(sp)))
  keys <- keys[nzchar(keys)]
  rank <- match(names(lv), keys)
  lv[order(is.na(rank), rank)]
}

# The verbs a table definition stands for, in the order a report is built:
# what tfl_table_plan() runs, and what tfl_table_code() writes.  `roles` are
# the plan's (the workbook's, and any given in the call), which decide the
# label column's name.
.plan_spec_steps <- function(roles, sp, ard_spec = NULL, derived = TRUE) {
  st <- list()
  add <- function(fun, ...) st[[length(st) + 1L]] <<- .spec_call(fun, ...)
  sa <- .ard_spec_table_args(sp)
  if (!is.null(sa[["sort"]]) || !is.null(sa[["sort_stat"]])) {
    add("plan_sort", sa[["sort"]], stat = sa[["sort_stat"]])
  }
  if (!is.null(sa[["rounding"]])) add("plan_digits", rounding = sa[["rounding"]])
  lv <- .ard_spec_levels(sp)
  # the variables' order: the values of the ARD's `variable` column
  vo <- .ard_spec_variable_order(sp)
  if (length(vo) && is.null(lv[["variable"]])) lv <- c(list(variable = vo), lv)
  lv <- .spec_levels_order(lv, roles, sp)
  de <- .ard_spec_drop_empty(sp)
  if (length(lv) || length(de)) {
    do.call(add, c(list("plan_levels"), as.list(lv),
                   if (length(de)) list(.drop_empty = de)))
  }
  lb <- .ard_spec_labels(sp)
  # derived: the variables' code-list labels, which a program writes but a
  # spec file does not (the study's lists are their one source); a column
  # the plan makes keeps its labels either way
  vl <- .ard_spec_value_labels(sp, ard_spec, derived = derived)
  # the variables' headings under `variable` (they never meet a variable's
  # value labels, SEX = c(F = )); a key column's label under its own key
  keycols <- unique(as.character(unlist(roles[c("cols", "rows")], use.names = FALSE)))
  lbv <- lb[!names(lb) %in% keycols]
  lbk <- lb[names(lb) %in% keycols]
  # a key column that has value labels too: its own label joins them (one
  # entry a variable, the label the sheets give winning)
  for (k in intersect(names(lbk), names(vl))) {
    vl[[k]] <- c(vl[[k]][names(vl[[k]]) != k], stats::setNames(unname(lbk[[k]]), k))
    lbk <- lbk[names(lbk) != k]
  }
  if (length(lb) || length(vl)) {
    # (a list: one heading is a map in the file too, its variable named)
    do.call(add, c(list("plan_labels"), if (length(lbv)) list(variable = as.list(lbv)), as.list(lbk), vl))
  }
  ne <- .ard_spec_nest(sp)
  if (length(ne)) do.call(add, c(list("plan_nest"), ne))
  if (!is.null(sa[["total"]])) {
    add("plan_total", label = sa[["total"]], position = sa[["total_position"]])
  }
  if (!is.null(sa[["stat_groups"]])) {
    do.call(add, c(list("plan_stat_groups"), sa[["stat_groups"]]))
  }
  cm <- .ard_spec_cells(sp)
  how <- sa[intersect(c("stats", "value", "na"), names(sa))]
  if (length(cm) || length(how)) do.call(add, c(list("plan_cells"), cm, how))
  fw <- .ard_spec_filter(sp)
  if (!is.null(fw)) {
    do.call(add, c(list("plan_filter", .spec_expr(fw$where)),
                   list(any = fw$any, parents = fw$parents)))
  }
  cp <- .ard_spec_compare(sp)
  if (!is.null(cp)) {
    do.call(add, c(list("plan_compare"), cp$cols,
                   list(by = cp$by, position = cp$position)))
  }

  # rows with no template: the display format of one statistic, for a
  # table that lays the statistics out as rows
  f <- sp$cells[is.na(sp$cells$template), , drop = FALSE]
  if (nrow(f)) {
    if (!identical(sa[["stats"]], "rows")) {
      .ard_stop(paste0(
        "The `cells` sheet has rows with no `template` -- a statistic's ",
        "display format --
  but the table is not `stats = rows`.  ",
        "Give those rows a template, or set
  `tables$stats` to `rows`."))
    }
    if (any(!is.na(f$variable) | !is.na(f$context))) {
      .ard_stop(paste0(
        "A `cells` row with no template formats one statistic across the ",
        "table;
  leave its `variable` and `context` blank."))
    }
    if (any(is.na(f$row))) {
      .ard_stop(paste0("A `cells` row with no template needs `row`: the ",
                       "statistic it formats, as the label column prints it."))
    }
    # decimals, or "3s" for three significant digits, keyed by the row
    # label: plan_digits(.rows = ) applies them to every value column
    dg <- ifelse(!is.na(f$signif), paste0(f$signif, "s"), f$digits)
    add("plan_digits", .rows = stats::setNames(
      .spec_digit_values(dg), f$row))
  }

  lay <- if (nrow(sp$layout)) .ard_spec_typed(sp$layout[1L, ], "layout")
         else list()
  pick <- function(prefix, map) {
    out <- list()
    for (k in names(map)) {
      v <- lay[[paste0(prefix, k)]]
      if (!is.null(v)) out[[map[[k]]]] <- v
    }
    out
  }
  a <- pick("stub_", c(vars = "vars", name = "name", indent = "indent",
                       summary = "group_summary", before = "before", heading = "heading"))
  if (length(a)) do.call(add, c(list("plan_stub"), a))
  if (isTRUE(lay[["group_page"]])) {
    add("plan_paginate_group", col = lay[["group_col"]],
        keep = if (identical(lay[["group_keep"]], FALSE)) FALSE,
        heading = lay[["group_heading"]], heading_at = lay[["group_heading_at"]])
  }
  a <- pick("group_", c(mode = "mode", collapse = "collapse"))
  # group_collapse TRUE: the outer row key (the first of table_plan(rows = ),
  # by its column name) -- plan_row_group(collapse = ) takes names or
  # positions (rtfreporter#850), the sheet says "the groups"
  if (isTRUE(a$collapse) || identical(toupper(as.character(a$collapse)), "TRUE")) {
    a$collapse <- .spec_outer_row_key(roles)
  }

  if (length(a)) do.call(add, c(list("plan_row_group"), a))
  a <- pick("blank_", c(where = "where", first = "first", last = "last",
                        counted = "counted"))
  if (length(a)) do.call(add, c(list("plan_blanks"), a))
  a <- pick("pages_", c(max_rows = "max_rows", split = "split",
                        break_before = "break_before",
                        min_group_rows = "min_group_rows",
                        cont_label = "cont_label", page_by = "page_by",
                        heading = "heading", heading_at = "heading_at",
                        na_label = "na_label"))
  if (length(a)) do.call(add, c(list("plan_paginate_rows"), a))
  a <- pick("colpages_", c(at = "at", cut_by = "cut_by", every = "every",
                           keep = "keep", fit = "fit",
                           allow_span_break = "allow_span_break",
                           order = "order"))
  if (length(a)) do.call(add, c(list("plan_paginate_cols"), a))

  sty <- if (nrow(sp$style)) .ard_spec_typed(sp$style[1L, ], "style")
         else list()
  # the report sheet's table_font_size_half_points: the table's own font size
  # (rtfreporter: a table's appearance is its plan's, not rtf_tables()'s)
  if (is.null(sty[["font_size_half_points"]])) {
    rp <- .ard_spec_report_font(sp)
    if (!is.null(rp)) sty[["font_size_half_points"]] <- rp
  }
  cl <- sp$columns
  ct <- lapply(seq_len(nrow(cl)), function(i)
    .ard_spec_typed(cl[i, , drop = FALSE], "columns"))
  flag <- function(k) vapply(ct, function(r) isTRUE(r[[k]]), NA)
  # auto_width sits on the style sheet (one row per report) but is a
  # question about the columns, so it goes to plan_columns() below
  auto_width <- sty[["auto_width"]]
  sty[["auto_width"]] <- NULL
  # and col_header_align is the header's, plan_col_header()
  hd_align <- sty[["col_header_align"]]
  sty[["col_header_align"]] <- NULL
  # a kind of row's rules, `top | bottom`, as the rtf_border() they stand for
  for (z in grep("^border_", names(sty), value = TRUE)) {
    sty[[z]] <- do.call(.spec_call, c(list("rtf_border"), as.list(
      stats::setNames(rep(TRUE, length(sty[[z]])), sty[[z]]))))
  }
  if (length(sty)) do.call(add, c(list("plan_style"), sty))
  # each cell style row, one plan_cell_style()
  for (i in seq_len(nrow(sp$cell_styles))) {
    cs <- .ard_spec_typed(sp$cell_styles[i, , drop = FALSE], "cell_styles")
    w <- cs[["where"]]
    cs[["where"]] <- if (!is.null(w)) .spec_formula(w)
    if (isTRUE(cs[["header"]])) cs[["header"]] <- TRUE else cs[["header"]] <- NULL
    cs <- cs[c("cols", "header", "where", "bold", "italic", "align", "color",
               "background", "underline", "indent_twips")]
    cs <- cs[!vapply(cs, is.null, NA)]
    do.call(add, c(list("plan_cell_style"), cs))
  }
  if (any(flag("hide"))) add("plan_hide", cl$column[flag("hide")])
  hd <- sp$col_header
  if (nrow(hd)) {
    cells <- hd[setdiff(names(hd), "output_id")]
    keep <- vapply(cells, function(v) any(!is.na(v)), NA)
    cells <- cells[keep]
    rownames(cells) <- NULL
    hn <- sa[["col_header_values"]]
    add("plan_col_header", header = cells,
        values = if (!is.null(hn))
          if (is.null(names(hn))) list(n = hn) else as.list(hn),
        col_header_align = hd_align)
  } else if (!is.null(hd_align)) {
    add("plan_col_header", col_header_align = hd_align)
  }
  w <- vapply(ct, function(r) r[["rel_width"]] %||% NA_real_, NA_real_)
  if (any(!is.na(w)) || any(flag("decimal_split")) || any(flag("row_title")) ||
      !is.null(auto_width) || !is.null(sa[["sep"]])) {
    add("plan_columns",
        widths = if (any(!is.na(w)))
          stats::setNames(w[!is.na(w)], cl$column[!is.na(w)]),
        decimal = if (any(flag("decimal_split"))) cl$column[flag("decimal_split")],
        row_title = if (any(flag("row_title"))) cl$column[flag("row_title")],
        auto_width = auto_width, sep = sa[["sep"]])
  }
  # in the recommended order -- the schema's ranks: the mapping (cells,
  # totals, comparisons, the rows kept), then the finishing (levels,
  # labels, digits, sort, header, stub, pages, columns, style); a verb said
  # twice (plan_digits' rounding, then its rows) keeps its order
  rank <- vapply(st, function(x) as.numeric(tfl_schema(x$fun)$rank %||% 1000), 0)
  st[order(rank, seq_along(st))]
}

#' The code of a table's plan, from its definition
#'
#' Writes the [rtfreporter::table_plan()] pipeline a table definition stands
#' for, one pipe from the ARD: [rtfreporter::normalize_ard()] (the hierarchy,
#' the overall row and the stack the definitions say), the
#' roles of its `tables` sheet in `table_plan()`, and one `plan_*()` verb
#' for each thing the other sheets say -- the same verbs, with the same
#' values, that `tfl_table_plan(data, spec)` applies.  The program then no
#' longer reads the workbook, and what the workbook cannot say (a cell style,
#' a step after the pages are made) is written under it by hand.
#'
#' @param spec A table definition ([tfl_read_table_spec()],
#'   [tfl_table_spec()]).
#' @param output_id The table, when the definition has several.
#' @param data The name of the ARD in the program: the pipe starts from it
#'   (`plan <- ard |> normalize_ard(...) |> table_plan(...)`).  With
#'   `normalize = FALSE`, the name of the data already normalized.
#' @param plan The name the plan is assigned to.
#' @param pipe `"|>"`, `"%>%"` or `"rstudio"` (RStudio's Insert Pipe
#'   Operator); `NULL` follows `getOption("rtfreporter.ard_pipe")`, else
#'   `"|>"` (see [rtfreporter::plan_template()]).
#' @param ard_spec The ARD definition ([tfl_ard_spec()]), for
#'   [rtfreporter::normalize_ard()]'s `hierarchy`; `NULL` for none.
#' @param normalize `TRUE` to write [rtfreporter::normalize_ard()] at the
#'   head of the pipe (its `hierarchy`, `overall` and `stack` from the
#'   definitions); `FALSE` when the program normalizes the ARD itself
#'   ([tfl_normalize_code()]).
#' @return The code, one element per line.
#' @seealso [tfl_report_code()] for the report around it.
#' @examples
#' spec <- tfl_read_table_spec(
#'   system.file("extdata", "ard-spec", "DM.xlsx", package = "tflspec"))
#' cat(tfl_table_code(spec), sep = "\n")
#' @export
tfl_table_code <- function(spec, output_id = NULL, data = "ard",
                           plan = "plan", pipe = NULL, ard_spec = NULL,
                           normalize = TRUE) {
  study_cl <- attr(spec, "study_codelists")
  if (!is.null(ard_spec)) ard_spec <- .ard_given(ard_spec, output_id, "tfl_table_code")$spec
  sp <- .ard_spec_scope(.as_spec(spec, "table", "tfl_table_code"), output_id)
  # (the study sheet's rounding is the setup's option, tfl_report_setup_code());
  # the items no column says (content_more), each in its place, too
  items <- .items_for_program(.plan_content_more(.plan_content_items(sp, ard_spec), sp$tables))
  # (the table's making card, canon 12-01, with the arguments the
  # definitions say; a normalize_ard() in content_more is the table's own:
  # not one more from the definitions)
  if (isTRUE(normalize)) {
    id <- output_id %||% attr(sp, "output_id")
    # plan_levels() the ARD already says, left out as from a YAML file
    # (.levels_prune()); not when the program's data part makes the data
    items <- .making_cards_first(.levels_prune_sheets(items, sp, ard_spec, id, study_cl = study_cl),
                                 args = .normalize_spec_args(sp, ard_spec, id, "tfl_table_code", guess = TRUE))
  }
  # BIGN's rows: the headings' N, not the table's -- the rule
  # tfl_content_code() follows (.bign_applies()): a workbook's report and
  # its spec file's write the same lines
  items <- .bign_header_items(items, tfl_r("bign"))
  used <- isTRUE(attr(items, "used"))
  attr(items, "used") <- NULL
  c(.bign_code(data, n = used, labels = .bign_labels(items, .bign_vars(items)),
               total = .bign_total(items), page = .bign_page(items)),
    .content_table_code(items, data = data, plan = plan, pipe = pipe))
}


# A table's content -- its items, in order (tfl_item()) -- as the program:
# `plan <- data |> table_plan(...) |> plan_*() ...`, the code lists of
# plan_levels() at the head.  An item from the study's copy of its series
# or from another definition on the template's chain carries a comment
# saying so.  What tfl_table_code() writes from
# a workbook, and tfl_content_code() from a spec file.
# A table's content as its pipeline: the steps on the data before the
# plan (normalize_ard(), the items before table_plan()), the head
# table_plan(), and the layers -- each a call as R takes it.  What
# tfl_content_code() writes and tfl_content_run() runs: the one list both
# read, so the two cannot differ.
.content_table_pipeline <- function(content, kind = "table") {
  if (.content_has_objects(content)) {
    .ard_stop(paste0("A content that holds objects (`name:`, `from:`, `calls:`) is written by ",
                     "tfl_content_code(); it is not run or measured from the items yet."))
  }
  fns <- vapply(content, function(it) .schema_fn_name(it$fn), "")
  # a listing has no roles: its plan is table_plan(data) with none
  if (identical(kind, "listing") && !"table_plan" %in% fns) {
    content <- c(list(tfl_item("table_plan", list())), content)
    fns <- c("table_plan", fns)
  }
  # (or a series function that makes the whole plan, a content function
  # such as tflspec_v1's sample_dm_table(), tflspec#1097: an entry at the
  # mapping stage that is no figure's)
  is_head <- fns == "table_plan" | vapply(fns, .content_series_head, NA)
  if (sum(is_head) != 1L) {
    .ard_stop(paste0("A table's content has one table_plan() item (its roles); ",
                     "this one has ", sum(is_head), "."))
  }
  pre <- fns %in% .content_data_steps
  content <- .content_cells_order(content, fns)
  # table_plan() is the head (the roles), not a layer: wherever the
  # layering put it, it starts the plan; the data's steps come before it,
  # the layers after, each keeping its order
  content <- c(content[pre], content[is_head], content[!pre & !is_head])
  calls <- .content_calls(content)
  n_pre <- sum(pre)
  list(pre = calls[seq_len(n_pre)], head = calls[[n_pre + 1L]],
       steps = calls[-seq_len(n_pre + 1L)],
       from = vapply(content[-seq_len(n_pre + 1L)], function(it) it$from %||% "own", ""))
}

# A series function (tflspec#1096) that makes a table's plan: its entry at
# the mapping stage, no figure's (tflspec#1097)
.content_series_head <- function(fn) {
  e <- tryCatch(.series_fn_entry_in_context(fn), error = function(e) NULL)
  !is.null(e) && identical(e$stage, "mapping") && is.null(e$figure)
}

# the functions a table's content may apply to the data before its plan
.content_data_steps <- c("normalize_ard")

# The content without its data steps (normalize_ard()): for a table of
# records (no ARD to normalize), a listing or a figure, and the report's
# own data code (`source: code`), whose steps make the data on their own.  A
# table's Rework (.content_rework()) comes after the content's normalize_ard()
.content_drop_data_steps <- function(content) {
  Filter(function(it) !.schema_fn_name(it$fn) %in% .content_data_steps, content)
}

# A table's Rework (`data.steps`, the old process_code): optional R after
# the normalize_ard() of the content and before table_plan(), starting
# from `data`.  Not a table of records (`source: dataset`: no ARD to
# normalize), nor the report's own data code (`source: code`), nor a
# listing or a figure: their steps stand alone, as they always did.
.content_rework <- function(output) {
  identical(output$kind, "table") &&
    !(output$data$source %||% "ard") %in% c("dataset", "code") &&
    length(.content_r_steps(output)) > 0L
}

# The content split into its normalize_ard() items and the rest
.content_rework_split <- function(content) {
  pre <- vapply(content, function(it) .schema_fn_name(it$fn) %in% .content_data_steps, NA)
  list(pre = content[pre], rest = content[!pre])
}

# The one check both routes make: a Rework starts from `data` and leaves
# `data`, so it names `data` somewhere.  Code that does not parse is left
# to R: the program (and tfl_content_run()) stop with R's own message.
.content_rework_need_data <- function(steps, who) {
  ok <- tryCatch("data" %in% all.names(parse(text = steps, keep.source = FALSE)),
                 error = function(e) TRUE)
  if (!ok) {
    .ard_stop(sprintf("%s: the data.steps leave no `data`, the data the plan is made from.", who))
  }
  invisible(TRUE)
}

# The line that makes `data` before a Rework: the content's normalize_ard()
# with its arguments, else the ARD as it is
.content_rework_normalize_code <- function(pre, object, pipe = NULL) {
  if (!length(pre)) return(paste("data <-", object))
  op <- .ard_pipe_op(pipe)
  calls <- vapply(.content_calls(pre), function(s) .spec_call_code(.content_print(s)), "")
  one <- paste("data <-", object, op, paste(calls, collapse = paste0(" ", op, " ")))
  if (length(calls) == 1L && !grepl("\n", calls, fixed = TRUE) && nchar(one) <= 80L) return(one)
  lines <- c(object, paste0("  ", calls))
  lines[-length(lines)] <- paste(lines[-length(lines)], op)
  lines[1L] <- paste("data <-", lines[1L])
  unlist(strsplit(lines, "\n", fixed = TRUE))
}

# plan_cells()'s entries in the order the sheets path writes them
# (.ard_spec_cells()): the keys of the variables the content names (its
# `variables` sheet, in that sheet's order) first, then the others (the
# kinds, the contexts, `default`) as they come; stats / value / na after.
# A layered content has the study default's keys first, which the sheets
# give after the table's own variables.
.content_cells_order <- function(content, fns, bridge = .plan_sheets_from_content) {
  i <- which(fns == "plan_cells")
  if (length(i) != 1L) return(content)
  args <- content[[i]]$args
  nm <- names(args)
  if (is.null(nm) || length(args) < 2L) return(content)
  sh <- tryCatch(bridge(content), error = function(e) NULL)
  v <- sh$variables
  ord <- if (is.data.frame(v) && nrow(v)) {
    if ("order" %in% names(v) && any(!is.na(v$order))) {
      v <- v[order(suppressWarnings(as.numeric(v$order)), na.last = TRUE), , drop = FALSE]
    }
    as.character(v$variable)
  } else character()
  how <- nm %in% c("stats", "value", "na", "notes") | !nzchar(nm)
  rank <- match(sub("\r.*$", "", nm), ord)
  rank[nm == "default" | how] <- NA
  o <- order(how, is.na(rank), rank)
  if (identical(o, seq_along(args))) return(content)
  content[[i]]$args <- args[o]
  content
}

.content_table_code <- function(content, data = "data", plan = "plan",
                                pipe = NULL, kind = "table", piped = FALSE) {
  op <- .ard_pipe_op(pipe)
  pl <- .content_table_pipeline(content, kind)
  head <- pl$head
  steps <- pl$steps
  from <- pl$from
  # the data's own steps make a pipe of their own into table_plan(); so does
  # a content object's `from:` (the plan's input is the pipe's start)
  if (length(pl$pre) || piped) {
    steps <- c(list(head), steps)
    from <- c("own", from)
    head <- NULL
  } else {
    head$args <- c(list(.spec_sym(data)), head$args)
  }
  # the levels as code lists at the head, cl_<variable> as the ARD programs
  # write them (the codes in their order, each named by its label when
  # plan_labels() has one), plan_levels() naming them
  cl <- character()
  label_of <- function(k) {
    for (s in steps) {
      if (!identical(s$fun, "plan_labels")) next
      x <- s$args[[k]]
      if (is.list(x) && length(x) && all(vapply(x, is.character, NA))) x <- unlist(x)
      if (is.character(x) && !is.null(names(x))) return(x)
    }
    NULL
  }
  for (i in seq_along(steps)) {
    if (!identical(steps[[i]]$fun, "plan_levels")) next
    a <- steps[[i]]$args
    # (the variables' order stays as it is: `variable` is no data variable)
    v <- setdiff(names(a), c(".drop_empty", "variable"))
    v <- v[vapply(a[v], is.character, NA)]
    if (!length(v)) next
    lists <- a[v]
    labelled <- logical()
    for (k in v) {
      lab <- if (is.null(names(a[[k]]))) label_of(k)
      labelled[k] <- !is.null(lab)
      if (labelled[[k]]) {
        lists[[k]] <- stats::setNames(ifelse(a[[k]] %in% names(lab), unname(lab[a[[k]]]), a[[k]]), a[[k]])
      }
    }
    cl <- c("# the code lists: each code in its order (its label, when it has one)",
            .codelists_lines(lists), "")
    for (k in v) {
      a[[k]] <- .spec_sym(if (labelled[[k]]) sprintf("names(%s)", .cl_name(k)) else .cl_name(k))
    }
    steps[[i]]$args <- a
  }
  first <- if (is.null(head)) data else .spec_call_code(.content_print(head), 0L)
  pre_lines <- vapply(pl$pre, function(s) paste0("  ", .spec_call_code(.content_print(s))), "")
  lines <- c(first, pre_lines,
             vapply(steps, function(s) paste0("  ", .spec_call_code(.content_print(s))), ""))
  lines[-length(lines)] <- paste(lines[-length(lines)], op)
  lines[1L] <- paste(plan, "<-", lines[1L])
  from <- c(rep("own", length(pre_lines)), from)
  # an item the report does not say itself: where it comes from
  note <- c("", vapply(from, function(f) {
    if (identical(f, "own")) return("")
    if (identical(f, "defaults")) return("  # (study default)")
    if (startsWith(f, "template:")) return(paste0("  # (template ", sub("^template:", "", f), ")"))
    if (startsWith(f, "style:")) return(paste0("  # (study style: ", sub("^style:", "", f), ")"))
    paste0("  # (pattern ", sub("^pattern:", "", f), ")")
  }, ""))
  lines <- unlist(lapply(seq_along(lines), function(i)
    c(if (nzchar(note[i])) note[i], lines[i])))
  .drop_attached_ns(c(.content_parts_code(content, pipe), cl,
                      unlist(strsplit(lines, "\n", fixed = TRUE))))
}
