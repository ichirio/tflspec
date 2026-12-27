# ============================================================================
#  A condition as variable and value: `where: {AESER: Y}` (SR1531 to SR1535)
# ============================================================================
#
#  A map of `variable: value` (or `variable: [values]`) is a condition:
#  one value is "equal", a list is "one of", two variables are "both"
#  (1-10-11-1); `~` is a blank (1-10-11-2).  The values are the YAML reader's:
#  `Y` and `N` stay text, a number with a leading zero stays text as written,
#  any other number is a number (1-10-11-3).  Anything else a map could hold
#  is an error with the way to write it (1-10-11-4).  The conditions are
#  turned into R text here, one function, for every place that takes a
#  condition (R/data_rows.R's .where_norm() calls it).

# The value a forgotten value is read as (`{AESER: }`): the reader keeps it
# in a condition's value, and the conversion refuses it (R/spec_yaml.R)
.tfl_empty <- function() structure(list(), class = "tfl_empty")

# A variable's name as R writes it: back-ticks when it is not a plain name
.wm_name <- function(x) if (identical(make.names(x), x)) x else paste0("`", x, "`")

# a text as an R string
.wm_chr <- function(x) encodeString(x, quote = "\"")

# One value as R text; NULL for a blank (`~`); the refusal's reason (a
# character(1) named "bad") for what a value may not be
.wm_value <- function(v) {
  if (is.null(v)) return(NULL)
  if (inherits(v, "tfl_empty")) return(structure("empty", bad = TRUE))
  if (is.logical(v) && length(v) == 1L && !is.na(v)) return(structure("logical", bad = TRUE))
  if (inherits(v, c("tfl_r", "tfl_unset")) || is.list(v) || length(v) != 1L || is.na(v)) {
    return(structure("other", bad = TRUE))
  }
  if (is.character(v)) return(.wm_chr(v))
  if (is.numeric(v)) return(as.character(v))
  structure("other", bad = TRUE)
}

# The conditions of a map, one R text a variable, named by the variable.
# `place`: where the map stands, for the message ("report T-14-3-1, data row
# aes_sub, `where`"); NULL: "`where`".
.where_map_r <- function(m, place = NULL) {
  at <- if (is.null(place)) "`where`" else place
  fail <- function(...) .ard_stop(at, ": ", ...)
  if (!length(m)) {
    fail("the map is empty, no condition. Remove `where:`, or write `{VARIABLE: value}`.")
  }
  nm <- names(m)
  out <- character()
  for (i in seq_along(m)) {
    k <- nm[[i]]
    if (is.null(k) || is.na(k) || !nzchar(k) || grepl("[=<>!&|(){}%+*/^,\"'`:#;~]", k)) {
      fail(sprintf("`%s` is not a variable name. A map says `variable: value`. Write the condition as R: `!r '%s'`.",
                   k %||% "", k %||% ""))
    }
    v <- m[[i]]
    # (a list of values: a list, or a vector the reader folded; a blank in it a NULL)
    vals <- if (is.list(v) && is.null(names(v)) && !inherits(v, c("tfl_r", "tfl_unset", "tfl_empty"))) v
            else if (length(v) > 1L && is.atomic(v) && is.null(names(v))) as.list(v)
            else if (is.list(v) && !is.null(names(v)) && !inherits(v, c("tfl_r", "tfl_unset", "tfl_empty"))) {
              fail(sprintf(paste0("`%s: {%s}`: a value is a text, a number or `~` (or a list of them). For `not`, a range or any ",
                                  "other operator write the condition as R: `!r '%s != \"...\"'`."),
                           k, paste(names(v), collapse = ", "), k))
            } else list(v)
    if (!length(vals) && is.list(v)) {
      fail(sprintf("`%s` has an empty list of values. Write the values, or `~` for a blank.", k))
    }
    blank <- FALSE
    q <- character()
    for (x in vals) {
      r <- .wm_value(x)
      if (is.null(r)) { blank <- TRUE; next }
      if (isTRUE(attr(r, "bad"))) {
        fail(switch(unclass(r)[1L],
          empty = sprintf("`%s` has no value. Write `~` for a blank, or a value.", k),
          logical = sprintf(paste0("`%s: %s`: YAML reads true / false as a yes / no value, not as text. ",
                                   "Write the text in quotes (`'%s'`), or write the condition as R: `!r '%s'`."),
                            k, tolower(as.character(x)), toupper(as.character(x)), k),
          sprintf(paste0("`%s`: a value is a text, a number or `~` (or a list of them). ",
                         "Write the condition as R: `!r '...'`."), k)))
      }
      q <- c(q, r)
    }
    nmk <- .wm_name(k)
    one <- if (length(q) == 1L) sprintf("%s == %s", nmk, q)
           else if (length(q) > 1L) sprintf("%s %%in%% c(%s)", nmk, paste(q, collapse = ", "))
    out[[k]] <- paste(c(one, if (blank) c(sprintf("is.na(%s)", nmk), sprintf("%s == \"\"", nmk))), collapse = " | ")
  }
  out
}

# ---- the two helpers tflplanner calls (the picking field, the writer) --------

# The R condition a map says, as ONE text: the variables "and", a condition
# with `|` of its own in brackets (as every joined condition is); NULL for
# a blank map.  `place`: as .where_map_r().
.where_to_r <- function(map, place = NULL) {
  x <- unname(.where_map_r(map, place))
  if (!length(x)) return(NULL)
  do.call(.tpl_and, as.list(x))
}

# The map an R condition says, or NULL when the condition does not fit one:
# a range, "not", an "or" across variables, a function, the same variable
# twice, a comparison with a name.  It reads the blank forms too
# (`is.na(X) | X == ""`, and `X %in% c("Y", NA, "")` of older files).
# What comes back is `.where_to_r()`'s input: text values as text (a
# "007" stays "007"), numbers as numbers, a blank NULL in the list.
.where_to_map <- function(r) {
  e <- if (is.character(r) && length(r) == 1L && !is.na(r)) tryCatch(str2lang(as.character(unclass(r))), error = function(err) NULL)
  if (is.null(e)) return(NULL)
  lit <- function(x) {
    if (is.character(x) && length(x) == 1L && !is.na(x)) return(x)
    if (is.numeric(x) && length(x) == 1L && !is.na(x)) return(if (x == round(x) && abs(x) < 2^31) as.integer(x) else x)
    NULL
  }
  paren <- function(x) { while (is.call(x) && identical(x[[1L]], as.name("("))) x <- x[[2L]]; x }
  sym <- function(x) if (is.name(x)) as.character(x) else NULL
  fn <- function(x) if (is.call(x) && is.name(x[[1L]])) as.character(x[[1L]]) else ""
  # a part of a condition of ONE variable: list(var, vals, blank_na, blank_chr)
  part <- function(x) {
    x <- paren(x)
    f <- fn(x)
    if (f == "==" && length(x) == 3L) {
      v <- sym(x[[2L]]); a <- x[[3L]]
      if (is.null(v)) return(NULL)
      if (identical(a, "")) return(list(var = v, vals = list(), blank_chr = TRUE))
      if (!is.null(lit(a))) return(list(var = v, vals = list(lit(a))))
      return(NULL)
    }
    if (f == "is.na" && length(x) == 2L) {
      v <- sym(x[[2L]])
      return(if (!is.null(v)) list(var = v, vals = list(), blank_na = TRUE))
    }
    if (f == "%in%" && length(x) == 3L) {
      v <- sym(x[[2L]]); s <- x[[3L]]
      if (is.null(v) || !is.call(s) || !identical(s[[1L]], as.name("c")) || length(s) < 2L) return(NULL)
      vals <- list(); na <- FALSE; em <- FALSE
      for (a in as.list(s)[-1L]) {
        if (is.logical(a) && length(a) == 1L && is.na(a)) { na <- TRUE; next }
        if (identical(a, "")) { em <- TRUE; next }
        l <- lit(a)
        if (is.null(l)) return(NULL)
        vals[[length(vals) + 1L]] <- l
      }
      return(list(var = v, vals = vals, blank_na = na, blank_chr = em))
    }
    NULL
  }
  # an item: parts of one variable joined by `|` (a value, is.na, == "")
  walk <- function(y) {
    y <- paren(y)
    if (fn(y) == "|" && length(y) == 3L) return(c(walk(y[[2L]]), walk(y[[3L]])))
    list(part(y))
  }
  item <- function(x) {
    ps <- walk(x)
    if (any(vapply(ps, is.null, NA))) return(NULL)
    vars <- unique(vapply(ps, function(p) p$var, ""))
    if (length(vars) != 1L) return(NULL)
    na <- any(vapply(ps, function(p) isTRUE(p$blank_na), NA))
    em <- any(vapply(ps, function(p) isTRUE(p$blank_chr), NA))
    # (a blank is both NA and empty, or it is no blank: an "or" of values alone is not a map)
    if (na != em) return(NULL)
    if (length(ps) > 1L && !na) return(NULL)
    list(var = vars, vals = unlist(lapply(ps, function(p) p$vals), recursive = FALSE), blank = na)
  }
  items <- list()
  collect <- function(y) {
    y <- paren(y)
    if (fn(y) == "&" && length(y) == 3L) { collect(y[[2L]]); collect(y[[3L]]); return(invisible()) }
    items[[length(items) + 1L]] <<- y
  }
  collect(e)
  out <- list()
  for (it in items) {
    z <- item(it)
    if (is.null(z) || z$var %in% names(out)) return(NULL)
    vals <- z$vals
    v <- if (z$blank && !length(vals)) NULL
         else if (z$blank) c(vals, list(NULL))
         else if (length(vals) == 1L) vals[[1L]]
         else if (all(vapply(vals, is.character, NA)) || all(vapply(vals, is.numeric, NA))) unlist(vals)
         else vals
    out[z$var] <- list(v)
  }
  if (length(out)) out
}

# A template argument that takes a condition (`input: condition`): a map of
# variable and value becomes the R condition (a tagged text, as `!r` is); a
# list holds its maps as R conditions too; anything else is as it was.
.where_arg_value <- function(val, place = NULL) {
  is_map <- function(v) is.list(v) && !is.null(names(v)) && length(v) > 0L &&
    !inherits(v, c("tfl_r", "tfl_unset", "tfl_empty", "tfl_call"))
  if (is_map(val)) return(tfl_r(.where_to_r(val, place)))
  if (is.list(val) && is.null(names(val)) && !inherits(val, c("tfl_r", "tfl_unset")) && any(vapply(val, is_map, NA))) {
    return(lapply(val, function(v) if (is_map(v)) tfl_r(.where_to_r(v, place)) else v))
  }
  val
}

# ---- an unchanged condition keeps its form (SR1535) --------------------------
#
# A part of a SPEC written anew (one population of data.yml, one report) holds
# its conditions as R text, the sheets' form.  A condition that was a map in
# the file before, and says the same R now, is that map again; one that was
# `!r` stays `!r` (never made a map), one that changed is its new R.
# `new` and `old`: the part as a list, the new one and the file's before
# (as `.yaml_read_file()` reads it).  Rows of a list are matched by `id` (or
# `group_id`, `population_id`, `record_id`), else by place when the lists have
# the same length.  The value is `new`, with the maps put back.
.where_keep_forms <- function(new, old) {
  is_map <- function(v) is.list(v) && !is.null(names(v)) && length(v) > 0L &&
    !inherits(v, c("tfl_r", "tfl_unset", "tfl_empty", "tfl_call"))
  txt <- function(v) as.character(unclass(v))[1L]
  same <- function(a, b) !is.na(a) && !is.na(b) && .r_same(a, b)
  # one condition's new value against the old: the old map when it says the same
  keep <- function(nw, od) {
    if (is.null(od) || is.null(nw)) return(nw)
    # old: a map alone
    if (is_map(od)) {
      want <- tryCatch(.where_map_r(od), error = function(e) NULL)
      if (is.null(want)) return(nw)
      items <- if (is.list(nw) && is.null(names(nw)) && !inherits(nw, "tfl_r")) nw else list(nw)
      items <- Filter(function(z) !is.null(z) && length(z) == 1L && !is.na(z), items)
      got <- vapply(items, txt, "")
      has <- function(x, y) all(vapply(x, function(a) any(vapply(y, function(b) same(a, b), NA)), NA))
      if (length(got) == length(want) && has(unname(want), got) && has(got, unname(want))) return(od)
      one <- tryCatch(.where_to_r(od), error = function(e) NULL)
      if (length(got) == 1L && !is.null(one) && same(got, one)) return(od)
      return(nw)
    }
    # old: a list of conditions, some maps: put back each map whose R the new list has
    if (is.list(od) && is.null(names(od)) && !inherits(od, "tfl_r") && any(vapply(od, is_map, NA))) {
      items <- if (is.list(nw) && is.null(names(nw)) && !inherits(nw, "tfl_r")) nw else list(nw)
      used <- rep(FALSE, length(items))
      out <- items
      for (o in Filter(is_map, od)) {
        want <- tryCatch(unname(.where_map_r(o)), error = function(e) NULL)
        if (is.null(want) || !length(want)) next
        at <- vapply(want, function(w) {
          k <- which(!used & vapply(items, function(z) !is.null(z) && length(z) == 1L && !is.na(z) && same(txt(z), w), NA))[1L]
          if (is.na(k)) NA_integer_ else k
        }, 1L)
        if (anyNA(at) || anyDuplicated(at)) next
        used[at] <- TRUE
        out[[at[1L]]] <- o
        out[at[-1L]] <- list(NULL)
      }
      out <- Filter(Negate(is.null), out)
      return(if (length(out) == 1L && !is.list(nw)) out[[1L]] else out)
    }
    nw
  }
  walk <- function(nw, od) {
    if (!is.list(nw) || inherits(nw, c("tfl_r", "tfl_unset")) || !is.list(od) || inherits(od, c("tfl_r", "tfl_unset"))) return(nw)
    if (!is.null(names(nw))) {
      for (k in names(nw)) {
        if (!nzchar(k) || is.null(od[[k]])) next
        nw[k] <- list(if (k %in% .where_keys) keep(nw[[k]], od[[k]]) else walk(nw[[k]], od[[k]]))
      }
      return(nw)
    }
    id_of <- function(r) {
      if (!is.list(r)) return(NA_character_)
      for (k in c("id", "population_id", "record_id", "group_id")) if (!is.null(r[[k]])) return(paste(k, as.character(unlist(r[[k]]))[1L]))
      NA_character_
    }
    ni <- vapply(nw, id_of, "")
    oi <- vapply(od, id_of, "")
    for (i in seq_along(nw)) {
      j <- if (!is.na(ni[i])) match(ni[i], oi) else if (length(nw) == length(od)) i else NA_integer_
      if (!is.na(j)) nw[i] <- list(walk(nw[[i]], od[[j]]))
    }
    nw
  }
  walk(new, old)
}
