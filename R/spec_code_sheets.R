# ============================================================================
#  A table's content: its items, and the bridge to and from the sheets
# ----------------------------------------------------------------------------
#  (Moved from R/spec_code.R, which has the steps and .spec_code().)
# ============================================================================

# ---- content: the items of a spec, one a function call -----------------------

# A table workbook's content: its roles as the table_plan() item, then one
# item a verb (.plan_spec_steps()), each argument as a spec file holds it
# (.schema_from_r()).  The bridge from the sheets: a workbook and a spec
# file reach the same code through it, and the converter to spec files
# writes its result.
.plan_content_items <- function(sp, ard_spec = NULL, derived = TRUE) {
  roles <- .plan_spec_roles(sp)
  steps <- .plan_spec_steps(roles, sp, ard_spec, derived)
  c(list(tfl_item("table_plan", .schema_from_r("table_plan", roles))),
    lapply(steps, function(st) tfl_item(st$fun, .schema_from_r(st$fun, st$args))))
}

#' The content of a table workbook as spec items
#'
#' @param spec A table definition ([tfl_read_table_spec()], [tfl_table_spec()])
#'   or the path(s) of its workbook(s).
#' @param output_id The table, when the definition has several; `NA` for the
#'   workbook's defaults alone (the rows with no output_id): the cards of
#'   the study's `standard_table_style.yml` (its copy of the series), with no
#'   table_plan() item.  The study's rounding
#'   is no item: it is the study's options.yml `rounding:`, which the
#'   converter writes.
#' @param own With `output_id`: `TRUE` for the table's own rows alone, the
#'   defaults left out -- what its spec file says itself (a value equal to
#'   the default is kept, as it was written).  `FALSE`: the defaults and the
#'   table's rows together, as the plan applies them.
#' @param ard_spec The ARD definition ([tfl_read_ard_spec()]): with it, the
#'   plan_levels() its ARD already says are left out (.levels_prune()) --
#'   with `own`, only the orders the code lists give.  `NULL`: none left out.
#' @return The items ([tfl_item()]), in the order the plan applies them:
#'   `table_plan()` with the roles first.
#' @keywords internal
#' @noRd
.plan_content_from_sheets <- function(spec, output_id = NULL, own = FALSE, ard_spec = NULL) {
  defaults <- length(output_id) == 1L && is.na(output_id)
  # (the study's lists, when the sheets carry them: a reference's rows)
  study_cl <- attr(spec, "study_codelists")
  sp <- .as_spec(spec, "table", ".plan_content_from_sheets",
                 output_id = if (defaults || isTRUE(own)) NULL else output_id)
  if (defaults || isTRUE(own)) {
    keep <- if (defaults) function(id) is.na(id) else function(id) !is.na(id) & id == output_id
    for (nm in names(.ard_spec_schema())) {
      d <- sp[[nm]]
      if (is.data.frame(d) && "output_id" %in% names(d)) {
        sp[[nm]] <- d[keep(d$output_id), , drop = FALSE]
      }
    }
    attr(sp, "output_id") <- if (defaults) NULL else output_id
  } else {
    sp <- .ard_spec_scope(sp, output_id)
  }
  # the study's rounding is options.yml's (`rounding:`),
  # not a content card of the defaults or of a table
  sp$study <- sp$study[0L]
  items <- .plan_content_items(sp, ard_spec, derived = FALSE)
  if (defaults && !length(items[[1L]]$args)) items <- items[-1L]
  if (!defaults && !is.null(ard_spec)) {
    items <- .levels_prune_sheets(items, sp, ard_spec, output_id %||% attr(sp, "output_id"),
                                  own = isTRUE(own), study_cl = study_cl)
  }
  .plan_content_more(items, sp$tables)
}

# the items the sheets cannot say, from the tables rows' content_more (YAML,
# tfl_sheets_from_spec()): each put by its verb's rank among the sheets'
# items; a table_plan() there is the table's whole (its row says none of it)
.plan_content_more <- function(items, tables) {
  if (!is.data.frame(tables) || !"content_more" %in% names(tables)) return(items)
  more <- do.call(c, c(list(list()), lapply(tables$content_more, .sheet_more_in, items = TRUE)))
  # (a report's data steps the planner row cannot hold are the converter's,
  # not an item; an argument marked `!sheet` is the sheets' item's, read in
  # its own form, .sheet_marks_take())
  more <- Filter(function(it) !identical(it$fn, .more_steps_fn), more)
  if (!length(more)) return(items)
  mk <- .sheet_marks_take(items, more)
  items <- mk$items
  more <- mk$more
  if (!length(more)) return(items)
  if (any(vapply(more, function(it) .card_is_head(it$fn, "table"), NA))) {
    items <- Filter(function(it) !.card_is_head(it$fn, "table"), items)
  }
  # (a verb's rest -- what its columns could not say -- is put with the
  # sheets' item of that verb: one item, as it was written.  Not a verb
  # whose items are layers of their own, plan_filter() ...  An argument on
  # both sides is one argument: the sheets' value, the grid's edit, is
  # used, and that is said)
  said <- character()
  named <- function(a) length(a) && !is.null(names(a)) && all(nzchar(names(a)))
  fns <- unique(vapply(more, function(it) it$fn, ""))
  for (fn in setdiff(fns, c(.plan_repeat_kept, .tpl_kinds_table()$creators$table))) {
    im <- which(vapply(more, function(it) identical(it$fn, fn), NA))
    ix <- which(vapply(items, function(it) identical(it$fn, fn), NA))
    if (length(im) != 1L || length(ix) != 1L) next
    a <- items[[ix]]$args
    r <- more[[im]]$args
    both <- intersect(names(a), names(r))
    if (length(both) && !(named(a) && named(r))) next
    if (length(both)) {
      said <- c(said, sprintf("%s(%s): on the sheets and in content_more; the sheets' value is used",
                              fn, paste(both, collapse = ", ")))
    }
    items[[ix]]$args <- c(a, r[!names(r) %in% both])
    more <- more[-im]
  }
  for (it in more) items <- .insert_by_rank(items, it)
  # (a normalize_ard() there is the table's own, the tables row's overall_label /
  # stack cells on it: tfl_table_code(), the YAML converter and the
  # app's reading of the sheets all come through here)
  out <- .content_ends(.nz_with_row(items, tables))
  if (length(said)) attr(out, "content_more_said") <- said
  out
}

# A call as the program writes it: an argument the schema marks
# `print: unnamed` (plan_col_header()'s header) goes without its name, as
# a person writes it -- the value is the same, by position.
.content_print <- function(cl) {
  ent <- tfl_schema(cl$fun)
  if (is.null(ent$args) || !length(cl$args)) return(cl)
  nm <- names(cl$args)
  for (a in names(ent$args)) {
    if (identical(ent$args[[a]]$print, "unnamed") && a %in% nm) nm[nm == a] <- ""
  }
  names(cl$args) <- nm
  cl
}

# The items as the calls they stand for (.spec_call()), their arguments as
# R takes them (.schema_to_r()).
.content_calls <- function(content) {
  k <- 0L
  lapply(content, function(it) {
    if (.is_part(it)) {
      k <<- k + 1L
      return(.part_call(it, k))
    }
    do.call(.spec_call, c(list(.schema_fn_name(it$fn)),
                          .schema_to_r(it$fn, it$args %||% list())))
  })
}

# ---- content -> sheets (the bridge's other way) -----------------------------

# The variables rows' order with each nested one placed after its parent:
# `vars` a named list of rows (`order` from plan_labels, `under` "RACE:
# Asian" from plan_nest); a nested row with no order goes after its parent
# and the parent's children already placed, and the orders are renumbered.
.nest_order <- function(vars) {
  has <- Filter(function(r) !is.null(r$order), vars)
  if (!length(has)) return(vars)
  parent_of <- function(v) {
    u <- vars[[v]]$under
    if (is.null(u)) NA_character_ else trimws(sub(":.*$", "", u))
  }
  seq_v <- names(has)[order(vapply(has, function(r) as.numeric(r$order), 0))]
  for (v in names(vars)) {
    p <- parent_of(v)
    if (!is.null(vars[[v]]$order) || is.na(p)) next
    at <- match(p, seq_v)
    if (is.na(at)) next
    while (at < length(seq_v) && identical(parent_of(seq_v[at + 1L]), p)) at <- at + 1L
    seq_v <- append(seq_v, v, after = at)
  }
  for (i in seq_along(seq_v)) vars[[seq_v[i]]]$order <- i
  vars
}

# Does a sheet's row hold a value no cell says as it is -- an R expression
# or call (.spec_expr(), .spec_call(), a formula, a function) -- anywhere in
# it?  .plan_sheets_from_content() writes its rows as text (`txt()`).
.bridge_holds_r <- function(x) {
  if (inherits(x, c("tfl_spec_expr", "tfl_spec_call", "tfl_spec_sym", "tfl_spec_formula")) ||
      is.language(x) || is.function(x)) {
    return(TRUE)
  }
  if (is.list(x)) return(any(vapply(x, .bridge_holds_r, NA)))
  FALSE
}

# Whether an item's arguments (those the sheets say) hold a text a cell does
# not keep: a blank, or a blank at either end (a separator " / ", a heading
# "  Total"), which the sheets read trimmed.  The item with a rest then goes
# whole, as for any other verb, so that nothing it says changes (#689).
# plan_col_header's cell texts may be blank ("" is no text), plan_labels'
# headings may not (a blank one is a value).
.cell_unsafe <- function(fn, args) {
  edge <- function(x) {
    x <- unlist(x, use.names = FALSE)
    is.character(x) && any(!is.na(x) & grepl("^\\s|\\s$", x))
  }
  # (`[[`: `$` would take header_sep for a missing header)
  switch(fn,
    plan_columns = edge(args[["sep"]]),
    plan_col_header = {
      h <- args[["header"]]
      edge(args[["lines"]]) || edge(if (is.data.frame(h)) h[["text"]] else lapply(h, function(cl) cl[["text"]]))
    },
    plan_labels = {
      x <- unlist(args, use.names = FALSE)
      is.character(x) && (edge(x) || any(!is.na(x) & !nzchar(x)))
    },
    FALSE)
}

# plan_col_header(lines = , span = ): each cell's span, as .plan_header_lines()
# works it out -- one value for every cell, or a list a header row, a value a
# cell named as the row's cells are -- as one character vector a row, with NA
# for "one" (a blank `span` cell).  NULL when the span is not a plain value
# the cells can hold (an expression, a list of the wrong length ...).
.lines_span <- function(lines, span) {
  no <- c("tfl_r", "tfl_call", "tfl_unset", "tfl_formula")
  if (inherits(span, no)) return(NULL)
  if (!is.list(lines) || !length(lines)) return(NULL)
  if (is.list(span) && length(span) != length(lines)) return(NULL)
  out <- vector("list", length(lines))
  for (i in seq_along(lines)) {
    nm <- names(lines[[i]])
    sp <- if (is.list(span)) span[[i]] else span
    if (inherits(sp, no) || !length(sp)) return(NULL)
    v <- vapply(seq_along(nm), function(j) {
      s1 <- if (!is.null(names(sp)) && nm[j] %in% names(sp)) sp[[nm[j]]] else
        if (is.null(names(sp))) sp[[1L]] else "each"
      if (!is.character(s1) || length(s1) != 1L || is.na(s1) || inherits(s1, no)) NA_character_
      else if (identical(s1, "one")) "" else s1
    }, "")
    if (anyNA(v)) return(NULL)
    out[[i]] <- ifelse(v == "", NA_character_, v)
  }
  out
}

# A table's content written to the sheets a workbook has -- the inverse of
# .plan_content_items(), verb by verb, in the sheets' own forms (`a | b`,
# `name = value`, a newline as \n).  What a sheet cannot say (plan_after(),
# a second plan_digits(), an expression as a label ...) is listed in
# attr(, "not_converted") and left out, never written approximately.  The
# app reads its grids from this while the workbook form is still its own.
#
# An argument a verb's branch does not read is not written; a branch that
# keeps an argument apart (rest_add()) gives it as the item's rest, an item
# of the same verb in attr(, "not_converted_rest").  tfl_sheets_from_spec()
# reads the sheets back and compares (.sheets_said()), so whatever does not
# come back is kept in content_more (#689).
.plan_sheets_from_content <- function(items, output_id = NULL) {
  id <- if (is.null(output_id)) NA_character_ else output_id
  lost <- character()
  rest <- list()
  ra <- list()
  orig <- list()
  ra_why <- character()
  rest_add <- function(name, why = NULL) {
    ra[name] <<- list(orig[[name]])
    if (!is.null(why)) ra_why <<- c(ra_why, why)
  }
  # (the items a miss is in, by their place among the items not
  # normalize_ard(): attr(, "not_converted_at"), the caller keeps them whole)
  lost_at <- integer()
  cur <- NA_integer_
  miss <- function(fn, what) {
    lost <<- c(lost, sprintf("%s: %s", fn, what))
    lost_at <<- c(lost_at, cur)
  }
  bar <- function(x) paste(as.character(x), collapse = " | ")
  # the sheets read raw text (tables, variables, cells, col_header) take a
  # value as it is; a leading or trailing blank is kept by quoting it
  esc <- function(x) {
    x <- as.character(x)
    ifelse(grepl("^\\s|\\s$", x), paste0("\"", x, "\""), x)
  }
  # roles: `name = column`, a constant heading as its quoted text
  refs <- function(x) {
    nm <- names(x) %||% rep("", length(x))
    v <- vapply(seq_along(x), function(i) {
      e <- x[[i]]
      if (inherits(e, "formula")) paste0("\"", eval(e[[2L]], baseenv()), "\"")
      else as.character(e)
    }, "")
    bar(ifelse(nzchar(nm) & nm != v, paste(nm, "=", v), v))
  }
  lgl <- function(x) if (isTRUE(x)) "TRUE" else if (identical(x, FALSE)) "FALSE"
  tb <- list(); study <- list()
  vars <- list(); cells <- list(); lay <- list(); sty <- list()
  labelled <- character()
  cols <- list(); cstyles <- list(); hdr <- list()
  var_row <- function(v) if (is.null(vars[[v]])) vars[[v]] <<- list(variable = v)
  col_row <- function(cn) if (is.null(cols[[cn]])) cols[[cn]] <<- list(column = cn)
  cell <- function(variable = NA_character_, context = NA_character_,
                   row = NA_character_, when = NA_character_, template = NA_character_,
                   digits = NA_character_, signif = NA_character_) {
    cells[[length(cells) + 1L]] <<- list(variable = variable, context = context,
      row = row, when = when, template = template, digits = digits, signif = signif)
  }
  # a chain: templates, guards (cond ~ "text") among them
  chain_rows <- function(v, variable, context = NA_character_, row = NA_character_) {
    els <- if (is.list(v)) v else as.list(v)
    for (e in els) {
      if (inherits(e, "formula") && length(e) == 3L) {
        # (numbers as written, not 5e-04: no scientific notation)
        op <- options(scipen = 100L)
        cond <- paste(deparse(e[[2L]]), collapse = " ")
        options(op)
        cell(variable, context, row, cond, eval(e[[3L]], baseenv()))
      } else if (is.character(e) && length(e) == 1L) {
        cell(variable, context, row, template = e)
      } else {
        return(FALSE)
      }
    }
    TRUE
  }
  # one plan_cells() / plan_compare() entry as `cells` rows of its key
  entry_rows <- function(fn, k, v) {
    parts <- strsplit(k, "\r", fixed = TRUE)[[1L]]
    var <- if (identical(k, "default")) NA_character_ else parts[1L]
    ctx <- if (length(parts) > 1L) parts[2L] else NA_character_
    if (inherits(v, "cell_rows")) {
      v <- unclass(v)
      for (lb in names(v)) {
        if (!chain_rows(v[[lb]], var, ctx, if (nzchar(lb)) lb else NA_character_)) {
          miss(fn, sprintf("%s: a line that is not templates and guards", k)); return()
        }
      }
      return()
    }
    if (is.character(v) && !is.null(names(v)) && all(nzchar(names(v))) &&
        !identical(fn, "plan_compare")) {
      for (lb in names(v)) cell(var, ctx, lb, template = v[[lb]])
      return()
    }
    if (is.list(v) && !is.null(names(v)) && all(nzchar(names(v)))) {
      for (lb in names(v)) {
        if (!chain_rows(v[[lb]], var, ctx, lb)) {
          miss(fn, sprintf("%s: a row that is not templates and guards", k)); return()
        }
      }
      return()
    }
    if (!chain_rows(v, var, ctx)) miss(fn, sprintf("%s: not templates and guards", k))
  }
  # the key columns the plan makes (a stack's pair, the statistics' groups):
  # their values' labels are the report's code list rows
  own <- ".stat_group"
  for (it in items) if (.card_is_data_step(it$fn) && length(it$args[["stack"]])) {
    own <- c(own, names(it$args[["stack"]]), paste0(names(it$args[["stack"]]), "_level"))
  }
  items <- Filter(function(it) !.card_is_data_step(it$fn), items)
  codes <- list()
  seen <- character()
  # the variables' rows as the sheet had them: the code writes
  # plan_levels() in the rows' order and plan_labels() in `order`'s; the
  # recommended order puts plan_levels() first, and plan_levels() is read
  # first wherever a file writes it
  calls <- .content_calls(items)
  at <- seq_along(calls)
  fns <- vapply(calls, function(cl) cl$fun, "")
  first <- match("plan_labels", fns)
  is_lv <- fns %in% .card_editor_fns("levels")
  if (!is.na(first) && any(is_lv[-seq_len(first)])) {
    lv <- which(is_lv & seq_along(fns) > first)
    calls <- append(calls[-lv], calls[lv], after = first - 1L)
    at <- append(at[-lv], at[lv], after = first - 1L)
  }
  for (j in seq_along(calls)) {
    cl <- calls[[j]]
    cur <- at[j]
    fn <- cl$fun
    a <- cl$args
    nm <- names(a) %||% rep("", length(a))
    pos <- a[!nzchar(nm)]
    named <- a[nzchar(nm)]
    orig <- items[[cur]]$args %||% list()
    ra <- list()
    ra_why <- character()
    # (an argument no branch below reads is not written:
    # tfl_sheets_from_spec() reads the sheets back and keeps what does not
    # come back in content_more, #689)
    if (fn %in% seen && !fn %in% c("plan_cell_style", "plan_levels", "plan_labels",
                                   "plan_digits")) {
      miss(fn, "a second call (a sheet holds one)"); next
    }
    seen <- c(seen, fn)
    snap <- list(tb, study, vars, cells, lay, sty, cols, cstyles, hdr, codes, labelled)
    switch(fn,
      table_plan = {
        if (!is.null(named[["cols"]])) tb$cols <- bar(named[["cols"]])
        if (!is.null(named[["rows"]])) tb$rows <- refs(named[["rows"]])
        if ("label" %in% names(named)) {
          lb <- named[["label"]]
          tb$label <- if (length(lb) == 1L && !is.list(lb) && is.na(lb)) "NA" else refs(lb)
        }
        if (!is.null(named[["show_keys"]])) tb$show_keys <- bar(named[["show_keys"]])
        if (!is.null(named[["stat"]])) miss(fn, "stat (your statistic columns) stays in code")
        if (!is.null(named[["value"]])) miss(fn, "value (a records plan) stays in code")
      },
      plan_sort = {
        if (length(pos)) {
          v <- unlist(pos, use.names = FALSE)
          tb$sort <- if (is.logical(v)) lgl(v) else bar(v)
        }
        if (!is.null(named[["stat"]])) tb$sort_stat <- named[["stat"]]
        if (!is.null(named[["keep"]])) miss(fn, "keep")
      },
      plan_digits = {
        if (!is.null(named[["rounding"]])) study$rounding <- named[["rounding"]]
        if (!is.null(named[[".rows"]])) {
          r <- named[[".rows"]]
          for (lb in names(r)) {
            v <- as.character(r[[lb]])
            if (grepl("s$", v)) cell(row = lb, signif = sub("s$", "", v))
            else cell(row = lb, digits = v)
          }
        }
        other <- setdiff(names(named), c("rounding", ".rows"))
        if (length(other)) miss(fn, paste0("digits by ", paste(other, collapse = ", "),
                                           " (write them into the templates)"))
      },
      plan_levels = {
        # the variables' order: the variables sheet's `order` (read after
        # the values' levels, whose rows keep the sheet's place)
        vo <- named[["variable"]]
        if (is.list(vo) && all(vapply(vo, is.character, NA))) vo <- unlist(vo)
        if (is.character(vo)) named[["variable"]] <- NULL else vo <- NULL
        # a named order (value = text): its text in the cell, `F = Female`
        lv_cell <- function(x) {
          nm <- names(x)
          if (is.null(nm)) return(bar(x))
          bar(ifelse(!is.na(nm) & nzchar(nm), paste(nm, "=", unname(x)), unname(x)))
        }
        for (v in setdiff(names(named), ".drop_empty")) {
          x <- named[[v]]
          if (is.list(x) && all(vapply(x, function(e) is.character(e) && length(e) == 1L, NA))) x <- unlist(x)
          if (!is.character(x)) { miss(fn, v); next }
          var_row(v); vars[[v]]$levels <- lv_cell(x)
        }
        for (v in named[[".drop_empty"]]) { var_row(v); vars[[v]]$empty_levels <- "hide" }
        # the variables: their order, and a heading a named element gives
        # (plan_labels(), read after, has the last word)
        vnm <- names(vo)
        for (k in seq_along(vo)) {
          nk <- if (!is.null(vnm) && !is.na(vnm[k]) && nzchar(vnm[k])) vnm[k] else unname(vo[k])
          var_row(nk); vars[[nk]]$order <- k
          if (!identical(nk, unname(vo[k]))) vars[[nk]]$label <- unname(vo[k])
        }
      },
      plan_labels = {
        # a variable's heading is one cell: a second text for it (from this
        # call or an earlier one) is not "put together" with the first --
        # the item goes whole to content_more (#689)
        twice <- function(v, x) v %in% labelled && !identical(vars[[v]]$label, x)
        # (what the variables sheet cannot say stays the item's rest, by its
        # name; `variable` is never split: the sheets read every heading
        # under it, so a part of it kept apart would replace the rest)
        keep_rest <- function(v, why) if (identical(v, "variable")) miss(fn, why) else rest_add(v, why)
        for (v in names(named)) {
          x <- named[[v]]
          if (is.list(x) && length(x) &&
              all(vapply(x, function(e) is.character(e) && length(e) == 1L, NA))) {
            x <- unlist(x)
          }
          # the variables' headings, plan_labels(variable = c(AGE = ...))
          if (identical(v, "variable") && is.character(x) && !is.null(names(x)) &&
              !anyNA(names(x)) && all(nzchar(names(x)))) {
            for (n in names(x)) {
              if (twice(n, unname(x[[n]]))) {
                miss(fn, sprintf("%s: a second text for its heading", n)); next
              }
              var_row(n); vars[[n]]$label <- unname(x[[n]])
              labelled <- c(labelled, n)
            }
            next
          }
          # a value's labels: a column the plan makes, its code list rows; a
          # data variable's are its code list's already (the ARD has them)
          if (is.character(x) && !is.null(names(x)) && !anyNA(names(x)) && all(nzchar(names(x)))) {
            if (!v %in% own) {
              keep_rest(v, sprintf(paste0("%s: a data variable's value labels go in the ",
                                          "report's code list (the ARD program puts them on the data)"), v))
              next
            }
            for (k in seq_along(x)) {
              codes[[length(codes) + 1L]] <- list(variable = v, value = names(x)[k],
                                                  label = unname(x[k]))
            }
            next
          }
          if (!is.character(x) || length(x) != 1L) {
            keep_rest(v, sprintf("%s: a value's labels stay in code", v)); next
          }
          if (twice(v, x)) {
            keep_rest(v, sprintf("%s: a second text for its heading", v)); next
          }
          var_row(v); vars[[v]]$label <- x
          labelled <- c(labelled, v)
        }
      },
      plan_nest = {
        for (v in names(named)) {
          x <- named[[v]]
          if (is.list(x) && length(x) == 1L && is.character(x[[1L]])) x <- unlist(x)
          if (!is.character(x) || length(x) != 1L || is.null(names(x))) { miss(fn, v); next }
          var_row(v); vars[[v]]$under <- paste0(names(x), ": ", x)
        }
      },
      plan_total = {
        tb$total <- named[["label"]] %||% "Total"
        if (!is.null(named[["position"]])) tb$total_position <- named[["position"]]
      },
      plan_stat_groups = {
        tb$stat_groups <- paste(vapply(names(named), function(g)
          paste(g, "=", paste(named[[g]], collapse = ", ")), ""), collapse = " | ")
      },
      plan_cells = {
        for (k in c("stats", "value")) if (!is.null(named[[k]])) tb[[k]] <- named[[k]]
        if (!is.null(named[["na"]])) tb$na <- esc(named[["na"]])
        if (!is.null(named[["notes"]])) miss(fn, "notes")
        for (k in setdiff(names(named), c("stats", "value", "na", "notes"))) {
          entry_rows(fn, k, named[[k]])
        }
        if (length(pos)) {
          if (length(pos) == 1L) entry_rows(fn, "default", pos[[1L]])
          else miss(fn, "several unnamed entries")
        }
      },
      plan_filter = {
        w <- vapply(pos, function(e) if (inherits(e, "tfl_spec_expr")) e$text
                    else paste(deparse(e), collapse = " "), "")
        tb$keep_where <- if (length(w) > 1L) paste0("(", w, ")", collapse = " & ") else w
        if (identical(named[["any"]], FALSE)) tb$keep_any <- "FALSE"
        if (identical(named[["parents"]], "drop")) tb$keep_parents <- "drop"
        if (!is.null(named[["by"]])) miss(fn, "by")
      },
      plan_compare = {
        cn <- setdiff(names(named), c("by", "position"))
        tb$compare <- bar(cn)
        if (!is.null(named[["by"]])) tb$compare_by <- named[["by"]]
        if (!is.null(named[["position"]])) tb$compare_position <- named[["position"]]
        for (k in cn) {
          v <- named[[k]]
          if (is.character(v) && !is.null(names(v))) {
            for (ctx in names(v)) cell(k, if (ctx == "default") NA_character_ else ctx, template = v[[ctx]])
          } else {
            entry_rows(fn, k, v)
          }
        }
      },
      plan_stub = {
        map <- c(vars = "stub_vars", name = "stub_name", indent = "stub_indent",
                 group_summary = "stub_summary", before = "stub_before", heading = "stub_heading")
        for (k in intersect(names(named), names(map))) lay[[map[[k]]]] <- named[[k]]
        # (no heading, "", is a quoted cell: a blank one is the default)
        if (identical(named[["heading"]], "")) lay$stub_heading <- "\"\""
      },
      plan_paginate_group = {
        lay$group_page <- TRUE
        if (!is.null(named[["col"]])) lay$group_col <- named[["col"]]
        if (!is.null(named[["keep"]])) lay$group_keep <- named[["keep"]]
        if (!is.null(named[["heading"]])) lay$group_heading <- named[["heading"]]
        if (!is.null(named[["heading_at"]])) lay$group_heading_at <- named[["heading_at"]]
      },
      plan_row_group = {
        if (!is.null(named[["mode"]])) lay$group_mode <- named[["mode"]]
        if (!is.null(named[["collapse"]])) lay$group_collapse <- named[["collapse"]]
        if (!is.null(named[["group_col"]])) miss(fn, "group_col")
      },
      plan_blanks = {
        map <- c(where = "blank_where", first = "blank_first", last = "blank_last",
                 counted = "blank_counted")
        # a blank-row rule (blank_rows_by_change() ...) or R: no column
        # says it, so the item goes whole to content_more (its other
        # arguments with it: no column is written)
        w <- named[["where"]]
        pos <- is.list(w) && length(w) && all(vapply(w, function(v)
          is.numeric(v) && length(v) == 1L && !is.object(v), NA))
        if (!is.null(w) && !pos && (is.list(w) || is.object(w) || !is.atomic(w))) {
          miss(fn, "where: a blank-row rule or R")
          map <- character()
        }
        for (k in intersect(names(named), names(map))) lay[[map[[k]]]] <- named[[k]]
      },
      # (the layout and style sheets' columns: an argument with none is not
      # written, and is kept by the check that reads the sheets back)
      plan_paginate_rows = {
        for (k in names(named)) {
          cn <- paste0("pages_", k)
          if (cn %in% names(.ard_spec_types$layout)) lay[[cn]] <- named[[k]]
        }
      },
      plan_paginate_cols = {
        for (k in names(named)) {
          cn <- paste0("colpages_", k)
          if (cn %in% names(.ard_spec_types$layout)) lay[[cn]] <- named[[k]]
        }
      },
      plan_style = {
        for (k in intersect(names(named), names(.ard_spec_types$style))) {
          v <- named[[k]]
          if (startsWith(k, "border_")) {
            if (!inherits(v, "tfl_spec_call") || !identical(v$fun, "rtf_border") ||
                !all(vapply(v$args, isTRUE, NA))) {
              miss(fn, sprintf("%s: a border with more than its sides", k)); next
            }
            sty[[k]] <- if (length(v$args)) bar(names(v$args)) else "none"
          } else sty[[k]] <- v
        }
      },
      plan_cell_style = {
        r <- named
        if (!is.null(r$where)) r$where <- if (inherits(r$where, "tfl_spec_formula")) r$where$text
                                         else paste(deparse(r$where), collapse = " ")
        if (!is.null(r[["border"]])) { miss(fn, "border"); r[["border"]] <- NULL }
        cstyles[[length(cstyles) + 1L]] <- r
      },
      plan_hide = {
        for (cn in unlist(pos, use.names = FALSE)) { col_row(cn); cols[[cn]]$hide <- TRUE }
      },
      plan_col_header = {
        h <- named[["header"]]
        lines <- named[["lines"]]
        # a span over the header lines is a cell of the `span` column, as
        # .plan_header_lines() makes it; one that is no plain value, or with no
        # lines to span, stays the rest -- with the lines it belongs to
        csp <- NULL
        # (`lines` with no span is "each" in rtfreporter; a blank span cell is "one")
        if (is.null(named[["span"]]) && !is.null(lines)) csp <- .lines_span(lines, "each")
        if (!is.null(named[["span"]])) {
          csp <- if (!is.null(lines)) .lines_span(lines, named[["span"]])
          if (is.null(csp)) {
            rest_add("span")
            if (!is.null(lines)) { rest_add("lines"); lines <- NULL }
          }
        }
        if (!is.null(lines)) {
          h <- do.call(rbind, lapply(seq_along(lines), function(i) {
            l <- lines[[i]]
            d <- data.frame(line = as.character(i), cols = names(l), text = unname(l),
                            stringsAsFactors = FALSE)
            if (!is.null(csp)) d$span <- csp[[i]]
            d
          }))
        }
        if (is.data.frame(h)) {
          for (i in seq_len(nrow(h))) {
            r <- as.list(h[i, , drop = FALSE])
            hdr[[length(hdr) + 1L]] <- r
          }
        }
        if (!is.null(named[["values"]])) {
          v <- named[["values"]]
          if (all(vapply(v, function(e) is.character(e) && length(e) == 1L, NA))) {
            tb$col_header_values <- if (identical(names(v), "n")) v$n
                           else paste(paste(names(v), "=", unlist(v)), collapse = " | ")
          } else rest_add("values", "values other than page / table")
        }
        if (!is.null(named[["col_header_align"]])) sty$col_header_align <- named[["col_header_align"]]
      },
      plan_columns = {
        w <- named[["widths"]]
        if (!is.null(w)) {
          if (is.null(names(w)) || !all(nzchar(names(w)))) rest_add("widths", "widths by position (a sheet names its columns)")
          else for (cn in names(w)) { col_row(cn); cols[[cn]]$rel_width <- w[[cn]] }
        }
        for (cn in named[["decimal"]]) { col_row(cn); cols[[cn]]$decimal_split <- TRUE }
        rt <- named[["row_title"]]
        if (is.numeric(unlist(rt))) rest_add("row_title", "row_title by position")
        else for (cn in rt) { col_row(cn); cols[[cn]]$row_title <- TRUE }
        if (!is.null(named[["auto_width"]])) sty$auto_width <- named[["auto_width"]]
        if (!is.null(named[["sep"]])) tb$sep <- named[["sep"]]
      },
      miss(fn, "a verb no sheet holds"))
    # an R value the branch put on a sheet as it is (plan_style(border =
    # rtf_border(...)), a call or an expression of any verb's argument): a
    # cell would hold its text, read back as a string -- not the call the
    # program runs.  The sheets are as before the item, and the item goes
    # whole to content_more, run as the program runs it (tfl_table_plan())
    if (!cur %in% lost_at && .bridge_holds_r(list(tb, study, vars, cells, lay, sty, cols,
                                                  cstyles, hdr, codes))) {
      tb <- snap[[1L]]; study <- snap[[2L]]; vars <- snap[[3L]]; cells <- snap[[4L]]
      lay <- snap[[5L]]; sty <- snap[[6L]]; cols <- snap[[7L]]; cstyles <- snap[[8L]]
      hdr <- snap[[9L]]; codes <- snap[[10L]]; labelled <- snap[[11L]]
      miss(fn, "an R value (a call or an expression) a sheet's cell would hold as text")
      next
    }
    # the item's rest: with a part the sheets say it is kept beside it; with
    # nothing else the sheets say, the item goes whole as before
    if (length(ra) && !cur %in% lost_at) {
      if (identical(snap, list(tb, study, vars, cells, lay, sty, cols, cstyles, hdr, codes, labelled))) {
        # (the reasons the branch gave; "no sheet says it" for the arguments no sheet has a column for)
        miss(fn, if (length(ra_why)) ra_why[1L] else sprintf("%s: no sheet says it", paste(names(ra), collapse = ", ")))
      } else if (.cell_unsafe(fn, orig[setdiff(names(orig), names(ra))])) {
        miss(fn, "a text the sheets would not keep, with arguments they cannot say")
      } else {
        rest[[length(rest) + 1L]] <- tfl_item(items[[cur]]$fn, ra[intersect(names(orig), names(ra))])
      }
    }
  }
  # one sheet's rows as text, the way a workbook holds them
  txt <- function(v) {
    if (is.null(v)) return(NA_character_)
    if (is.logical(v)) return(lgl(v) %||% NA_character_)
    if (length(v) > 1L) return(bar(v))
    as.character(v)
  }
  frame <- function(rows) {
    if (!length(rows)) return(NULL)
    keys <- unique(unlist(lapply(rows, names)))
    df <- as.data.frame(lapply(stats::setNames(keys, keys), function(k)
      vapply(rows, function(r) txt(r[[k]]), "")), stringsAsFactors = FALSE)
    cbind(output_id = rep(id, nrow(df)), df, stringsAsFactors = FALSE)
  }
  # with no `order` (no plan_levels(variable = )), the labelled variables'
  # rows in plan_labels()'s order, so the labels come back as written
  if (!any(vapply(vars, function(r) !is.null(r$order), NA))) {
    at <- which(names(vars) %in% labelled)
    vars[at] <- vars[unique(labelled)]
    names(vars)[at] <- unique(labelled)
  }
  # a nested variable (plan_nest) with no heading of its own: its place is
  # right after the variable it goes under (and that one's children before it)
  vars <- .nest_order(vars)
  sheets <- list(
    tables = frame(list(lapply(tb, txt))),
    variables = frame(unname(vars)),
    cells = frame(cells),
    layout = if (length(lay)) frame(list(lay)),
    style = if (length(sty)) frame(list(sty)),
    columns = frame(unname(cols)),
    cell_styles = frame(cstyles),
    col_header = frame(hdr),
    study = if (length(study)) unlist(study))
  sp <- do.call(tfl_table_spec, Filter(Negate(is.null), sheets))
  if (length(codes)) {
    ord <- stats::ave(seq_along(codes), vapply(codes, `[[`, "", "variable"), FUN = seq_along)
    for (i in seq_along(codes)) codes[[i]]$order <- ord[i]
    sp$codelists <- frame(codes)
  }
  attr(sp, "not_converted") <- lost
  attr(sp, "not_converted_at") <- sort(unique(lost_at[!is.na(lost_at)]))
  attr(sp, "not_converted_rest") <- rest
  sp
}
