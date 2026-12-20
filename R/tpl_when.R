# `when:` on a template's cards and rows (plan 18, canon tfl_dev 240089e)
#
# A template's content card, data row or analysis row, and a report's own
# content card, may carry `when:`: the item is placed only when the
# condition holds.  Two forms, no R:
#   when: "{x}"        the param x is TRUE (x is a logical param)
#   when: {x: value}   the param x equals the value (a list of values: one of
#                      them); text compare after as.character()
# x may also be a name of the template's derive: (SR0104): "{x}" places the
# item when its value is TRUE.
# It is read by .tr_when_apply() in .tr_resolve (after the params and
# derive:, before the rows and cards are filled), and taken off: nothing
# downstream sees a `when:` key.  An item left out is listed, with its
# reason, in the result's "not_placed" (attribute of the resolved output).

# The keys of a content card that are not its function (.card_split(), the
# one place that tells them from the function): `when` and `id` (a
# modifier card's name, which a definition below replaces or removes it by,
# R/tpl_chain.R .cards_over()).
.card_reserved <- c("when", "id")

# A card as its function and its reserved keys.  NULL for a card that has
# none (it stays as it is); a card with reserved keys is one function and
# those: `list(card = the card without them, reserved = them)`.
.card_split <- function(card, where) {
  if (!is.list(card) || inherits(card, c("tfl_r", "tfl_unset", "tfl_item")) ||
      is.null(names(card))) {
    return(NULL)
  }
  res <- names(card) %in% .card_reserved
  if (!any(res)) return(NULL)
  fns <- names(card)[!res]
  if (length(fns) != 1L || !nzchar(fns)) {
    stop(where, ": a card is one function, with the keys ", paste(.card_reserved, collapse = ", "),
         " beside it (it has ", if (length(fns)) paste(fns, collapse = ", ") else "no function", ").",
         call. = FALSE)
  }
  list(card = card[!res], reserved = card[res])
}

# the form as written, for a message
.when_text <- function(when) {
  if (is.character(when) && length(when) == 1L && !is.na(when)) return(paste0("\"", when, "\""))
  if (is.list(when) && !is.null(names(when)) && length(when) == 1L) {
    v <- tryCatch(paste(as.character(unlist(when[[1L]])), collapse = ", "), error = function(e) "?")
    return(paste0("{", names(when), ": ", v, "}"))
  }
  tryCatch(paste(deparse(unclass(when), width.cutoff = 60L), collapse = " "), error = function(e) "(not text)")
}

# The condition as {param, values} (values NULL: the first form), or a stop.
.when_read <- function(when, defs, where) {
  bad <- function() {
    stop(where, ": when: ", .when_text(when), " is not a form of `when:`; write `when: \"{x}\"` ",
         "(x a logical param) or `when: {x: value}` (no R expressions).", call. = FALSE)
  }
  param_of <- function(p) {
    if (!p %in% c(defs$name, attr(defs, "derived"))) {
      stop(where, ": when: ", .when_text(when), ": ", p, " is not a param of the template ",
           "(nor a name of its derive:).", call. = FALSE)
    }
    p
  }
  if (inherits(when, c("tfl_r", "tfl_unset"))) bad()
  if (is.character(when) && length(when) == 1L && !is.na(when)) {
    if (!grepl(paste0("^", .tr_ref_re, "$"), when, perl = TRUE)) bad()
    p <- param_of(sub(paste0("^", .tr_ref_re, "$"), "\\1", when, perl = TRUE))
    # (a derive: name (SR0104): its value is tested when the item is read,
    # TRUE places it; a param is a logical param)
    if (p %in% defs$name && !identical(defs$type[match(p, defs$name)], "logical")) {
      stop(where, ": when: \"{", p, "}\" needs a logical param (", p, " is ",
           defs$type[match(p, defs$name)], ").", call. = FALSE)
    }
    return(list(param = p, values = NULL, derived = !p %in% defs$name, where = where))
  }
  if (is.list(when) && !is.null(names(when)) && length(when) == 1L && nzchar(names(when))) {
    v <- when[[1L]]
    ok <- !is.null(v) && !inherits(v, c("tfl_r", "tfl_unset")) &&
      (is.atomic(v) || (is.list(v) && is.null(names(v)) &&
                          all(vapply(v, function(e) is.atomic(e) && length(e) == 1L, NA)))) &&
      length(v) >= 1L
    if (!ok) bad()
    return(list(param = param_of(names(when)), values = as.character(unlist(v)), derived = FALSE,
                where = where))
  }
  bad()
}

# Whether the condition holds on the params' values: list(placed, reason)
.when_test <- function(cond, env) {
  p <- cond$param
  val <- env[[p]]
  if (is.null(cond$values)) {
    # (a derive: name tested alone is TRUE or FALSE, or not set -- an `if:`
    # that does not hold and has no `else:`; any other value would leave
    # its item out without a word)
    if (isTRUE(cond$derived) && !is.null(val) && !(is.logical(val) && length(val) == 1L && !is.na(val))) {
      stop(cond$where, ": when: \"{", p, "}\": ", p, " is a name of derive: and its value is not ",
           "TRUE or FALSE (", .when_text(val), "); write `when: {", p, ": value}` to test its value.",
           call. = FALSE)
    }
    return(list(placed = isTRUE(val),
                reason = if (isTRUE(val)) paste0(p, " is true") else
                  paste0(p, if (isFALSE(val)) " is false" else " is not true"),
                param = p, expect = TRUE, value = val))
  }
  # (a list param never equals)
  one <- !is.null(val) && !is.list(val) && length(val) == 1L && !is.na(val)
  hit <- one && as.character(val) %in% cond$values
  list(placed = hit,
       reason = paste0(p, if (hit) " is " else " is not ",
                       if (length(cond$values) > 1L) "one of ",
                       paste(cond$values, collapse = ", ")),
       param = p, expect = cond$values, value = val)
}

# Is the card a named plot with cards of its own that carry a `when:`?
.when_is_plot <- function(card) {
  if (!is.list(card) || is.null(names(card)) || inherits(card, c("tfl_r", "tfl_unset", "tfl_item"))) return(FALSE)
  v <- card[!names(card) %in% .card_reserved]
  if (length(v) != 1L || !is.list(v[[1L]]) || !is.null(names(v[[1L]])) || inherits(v[[1L]], "tfl_r")) return(FALSE)
  any(vapply(v[[1L]], function(e) is.list(e) && "when" %in% names(e), NA))
}

# The items of one list (`kind`: "card", "data" or "analysis") kept to those
# whose `when:` holds, `when:` taken off the rest.  `what` names the template
# or report in a message.  A list that is not a plain list of items (a map)
# is left as it is.  `layer`: "template" or "report" (whose list it is).
# A named plot's cards (`trend: [{ggplot: ...}, ...]`) are read the same way,
# `plot` its name: their conditions' kind is "layer", their id the plot.
# -> list(items, conditions: a list of one-row lists, one for each item that
# carried a `when:`, placed or not)
.tr_when_items <- function(items, kind, env, defs, what, layer = "template", plot = NULL) {
  out <- list(items = items, conditions = list())
  if (!is.list(items) || !is.null(names(items)) || !length(items)) return(out)
  keep <- list()
  for (i in seq_along(items)) {
    it <- items[[i]]
    id <- if (is.list(it) && !is.null(names(it)) && kind != "card") it[["id"]] else NULL
    fn <- NA_character_
    w <- NULL
    has <- FALSE
    if (kind == "card") {
      if (is.list(it) && !is.null(names(it)) && length(it) == 1L) fn <- names(it)
      # (a report's card read from its file: a tfl_item, its `when:` the raw form)
      if (inherits(it, "tfl_item")) {
        fn <- it$fn
        if (!is.null(it[["when"]])) {
          has <- TRUE
          w <- it[["when"]]
          it[["when"]] <- NULL
        }
      }
      sp <- .card_split(it, sprintf("%s: card %d", what, i))
      if (!is.null(sp)) {
        has <- "when" %in% names(sp$reserved)
        w <- sp$reserved[["when"]]
        fn <- names(sp$card)
        # (the card keeps its `id:`, which .cards_over() places it by; only
        # its `when:` is taken here)
        it <- c(sp$reserved[setdiff(names(sp$reserved), "when")], sp$card)
      }
    } else if (is.list(it) && !is.null(names(it)) && "when" %in% names(it)) {
      has <- TRUE
      w <- it[["when"]]
      it <- it[names(it) != "when"]
    }
    if (has) {
      where <- sprintf("%s: %s %d%s", what, if (kind == "card") "card" else paste(kind, "row"), i,
                       if (kind == "card") paste0(" (", fn, ")") else
                         if (length(id)) paste0(" (", as.character(id)[1L], ")") else "")
      res <- .when_test(.when_read(w, defs, where), env)
      out$conditions[[length(out$conditions) + 1L]] <- list(
        kind = if (is.null(plot)) kind else "layer", layer = layer,
        id = if (!is.null(plot)) plot else if (length(id) == 1L && !is.na(id)) as.character(id) else NA_character_,
        position = i, fn = fn, reason = res$reason, param = res$param,
        expect = list(res$expect), value = list(res$value), placed = res$placed)
      if (!res$placed) next
    }
    if (kind == "card" && .when_is_plot(it)) {
      at <- setdiff(names(it), .card_reserved)
      r <- .tr_when_items(it[[at]], kind, env, defs, sprintf("%s: plot %s", what, at), layer, plot = at)
      it[[at]] <- r$items
      out$conditions <- c(out$conditions, r$conditions)
    }
    keep[[length(keep) + 1L]] <- it
  }
  out$items <- keep
  out
}

# The items that carried a `when:` as one data frame ("conditions"; the left-out
# ones, without `placed`, are "not_placed"): kind ("card", "layer" a card of
# a named plot, "data", "analysis"), layer ("template" or
# "report": the list the item is in, `position` is its place there), id,
# position, fn, reason (an English sentence, for the console: why it is
# placed or left out), placed, and the condition as data for a screen
# that words it itself: param (its name), expect (a list column: TRUE for
# `when: "{x}"`, the value(s) for `when: {x: value}`) and value (a list
# column: the param's value at resolve time, NULL when it has none)
.tr_when_frame <- function(rows) {
  col <- function(k, type) vapply(rows, function(r) r[[k]], type)
  lst <- function(k) lapply(rows, function(r) r[[k]][[1L]])
  d <- data.frame(kind = col("kind", ""), layer = col("layer", ""), id = col("id", ""),
                  position = col("position", 1L), fn = col("fn", ""), reason = col("reason", ""),
                  param = col("param", ""), placed = col("placed", NA), stringsAsFactors = FALSE)
  d$expect <- lst("expect")
  d$value <- lst("value")
  d[c("kind", "layer", "id", "position", "fn", "reason", "param", "expect", "value", "placed")]
}

# The left-out rows of "conditions": "not_placed" (the same columns, no `placed`)
.tr_not_placed <- function(conditions) {
  d <- conditions[!conditions$placed, setdiff(names(conditions), "placed"), drop = FALSE]
  rownames(d) <- NULL
  d
}

# `when:` read over the template's data rows, analysis items and content
# cards and the report's own cards, once the params and derive: are set.
# -> list(tpl, report, conditions, not_placed)
.tr_when_apply <- function(tpl, report, env, defs, template, id) {
  what <- sprintf("template %s", template)
  # (the template's derive: names: `when:` may name one too, SR0104)
  attr(defs, "derived") <- setdiff(names(tpl$derive %||% list()), defs$name)
  np <- list()
  for (k in c("data", "analysis", "content")) {
    if (is.null(tpl[[k]])) next
    r <- .tr_when_items(tpl[[k]], switch(k, data = "data", analysis = "analysis", content = "card"),
                        env, defs, what, "template")
    tpl[[k]] <- r$items
    np <- c(np, r$conditions)
  }
  if (is.list(report[["content"]])) {
    r <- .tr_when_items(report[["content"]], "card", env, defs,
                        sprintf("report %s (template %s)", id %||% "?", template), "report")
    report[["content"]] <- r$items
    np <- c(np, r$conditions)
  }
  cd <- .tr_when_frame(np)
  list(tpl = tpl, report = report, conditions = cd, not_placed = .tr_not_placed(cd))
}

# A report's data row adds no `when:` (it is a key of the template's rows)
.tr_when_rows_stop <- function(rows, template) {
  if (!is.list(rows) || !is.null(names(rows))) return(invisible())
  for (i in seq_along(rows)) {
    if (is.list(rows[[i]]) && "when" %in% names(rows[[i]])) {
      stop("template ", template, ": data row ", i, ": `when:` is a key of the template's rows; ",
           "a report's data row does not carry it.", call. = FALSE)
    }
  }
  invisible()
}
