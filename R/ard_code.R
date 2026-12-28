# The ARD program as a person writes it: the layout of a call, the helpers
# of the setup, and the program's lines (data, analysis data, analyses)

# A call as the tidyverse style writes it: on one line when it fits in 80
# characters, else an argument a line, two spaces in, the closing bracket
# on a line of its own.  An argument is a string (written as it is) or a
# call of its own, laid out the same way; a named one is `name = value`.
.cl <- function(fn, args = list()) {
  structure(list(fn = fn, args = as.list(args)), class = "tfl_cl")
}

# how wide a line will be once the attached packages' `pkg::` go
# (.drop_attached_ns())
.vis_width <- function(s) {
  pk <- .attached()
  if (length(pk)) {
    s <- gsub(sprintf("\\b(%s)::(?!:)", paste(pk, collapse = "|")), "", s,
              perl = TRUE)
  }
  max(c(0L, nchar(strsplit(s, "\n", fixed = TRUE)[[1L]])))
}

# A call (.cl()) as code; `lead`: what comes before it on its first line
.lay <- function(x, lead = 0L, width = 80L) {
  if (!inherits(x, "tfl_cl")) return(x)
  a <- x$args
  nm <- names(a) %||% rep("", length(a))
  pre <- ifelse(nzchar(nm), paste0(.r_arg_name(nm), " = "), "")
  flat <- vapply(seq_along(a), function(i)
    paste0(pre[i], .lay(a[[i]], width = Inf)), "")
  one <- paste0(x$fn, "(", paste(flat, collapse = ", "), ")")
  if (!length(a) || (!grepl("\n", one, fixed = TRUE) &&
                     lead + .vis_width(one) <= width)) {
    return(one)
  }
  parts <- vapply(seq_along(a), function(i)
    gsub("\n", "\n  ", paste0(pre[i], .lay(a[[i]], 2L + nchar(pre[i]), width)),
         fixed = TRUE), "")
  paste0(x$fn, "(\n  ", paste(parts, collapse = ",\n  "), "\n)")
}

# A call laid out filling its lines: when it does not fit, a call of plain
# arguments (no call among them) wraps them under its opening bracket, as
# many a line as fit (ard_value(ard, "KM", "prob", "estimate",
#           level = 0.5)); one with calls among them puts an argument a
# line, each laid out the same way.
.lay_fill <- function(x, lead = 0L, width = 80L) {
  # `lead`: the column the call starts at, on its first line; the lines
  # after it are written from the line's start
  if (!inherits(x, "tfl_cl")) return(x)
  one <- .lay(x, lead, Inf)
  if (!grepl("\n", one, fixed = TRUE) && lead + .vis_width(one) <= width) return(one)
  a <- x$args
  nm <- names(a) %||% rep("", length(a))
  pre <- ifelse(nzchar(nm), paste0(.r_arg_name(nm), " = "), "")
  plain <- !vapply(a, inherits, NA, "tfl_cl")
  if (all(plain)) {
    parts <- paste0(pre, unlist(a))
    pad <- lead + nchar(x$fn) + 1L
    rows <- character()
    cur <- ""
    for (k in seq_along(parts)) {
      piece <- paste0(parts[k], if (k < length(parts)) "," else ")")
      try <- if (nzchar(cur)) paste(cur, piece) else piece
      if (nzchar(cur) && pad + nchar(try) > width) {
        rows <- c(rows, cur)
        cur <- piece
      } else cur <- try
    }
    rows <- c(rows, cur)
    return(paste0(x$fn, "(", paste(rows, collapse = paste0("\n", strrep(" ", pad)))))
  }
  ps <- vapply(seq_along(a), function(i)
    paste0("  ", pre[i], .lay_fill(a[[i]], 2L + nchar(pre[i]), width)), "")
  paste0(x$fn, "(\n", paste(ps, collapse = ",\n"), "\n)")
}

# `name <- head |> step |> ...`: a step a line, two spaces in (no name:
# the pipe alone)
.pipe_code <- function(name, head, steps = list()) {
  steps <- Filter(Negate(is.null), steps)
  to <- if (!is.null(name)) paste(name, "<- ") else ""
  # every line but the last ends in " |>": 3 columns of its 80
  first <- .lay(head, lead = nchar(to), width = if (length(steps)) 77L else 80L)
  if (!length(steps)) return(paste0(to, first))
  last <- length(steps)
  s <- vapply(seq_along(steps), function(i)
    gsub("\n", "\n  ", .lay(steps[[i]], lead = 2L,
                             width = if (i < last) 77L else 80L), fixed = TRUE), "")
  paste0(to, first, " |>\n  ", paste(s, collapse = " |>\n  "))
}

# c("a", "b") (one: "a")
.c_str <- function(v) if (length(v) == 1L) q(v) else .cl("c", q(v))

# The arguments a person wrote (`args`), one string each
.split_args <- function(x) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(x))) return(character())
  ch <- strsplit(x, "", fixed = TRUE)[[1L]]
  depth <- 0L
  quote <- character()
  cut <- integer()
  for (i in seq_along(ch)) {
    if (length(quote)) {
      if (ch[i] == quote && (i == 1L || ch[i - 1L] != "\\")) quote <- character()
      next
    }
    if (ch[i] %in% c("\"", "'", "`")) quote <- ch[i]
    else if (ch[i] %in% c("(", "[", "{")) depth <- depth + 1L
    else if (ch[i] %in% c(")", "]", "}")) depth <- depth - 1L
    else if (ch[i] == "," && depth == 0L) cut <- c(cut, i)
  }
  parts <- trimws(substring(x, c(1L, cut + 1L), c(cut - 1L, nchar(x))))
  parts[nzchar(parts)]
}

# The terminal tokens of R code, in their order (NULL when it does not
# parse)
.code_tokens <- function(code) {
  pd <- tryCatch(utils::getParseData(parse(text = code, keep.source = TRUE)),
                 error = function(e) NULL)
  if (is.null(pd) || !nrow(pd)) return(NULL)
  pd <- pd[pd$terminal, , drop = FALSE]
  pd[order(pd$line1, pd$col1), , drop = FALSE]
}

# R code with the names `names(map)` written as `map`: the symbols of the
# parsed code only (an argument's name, `x$name`, a string or a comment
# keep theirs)
.rename_symbols <- function(code, map) {
  if (is.na(code) || !nzchar(code)) return(code)
  pd <- tryCatch(utils::getParseData(parse(text = code, keep.source = TRUE)),
                 error = function(e) NULL)
  if (is.null(pd) || !nrow(pd)) return(code)
  tk <- pd[pd$terminal, , drop = FALSE]
  tk <- tk[order(tk$line1, tk$col1), , drop = FALSE]
  prev <- c("", tk$token[-nrow(tk)])
  hit <- which(tk$token == "SYMBOL" & tk$text %in% names(map) &
                 !prev %in% c("'$'", "'@'"))
  # inside a function with an argument of that name: the argument's
  pos <- function(l, c) l * 1e5 + c
  for (f in pd$parent[pd$token == "FUNCTION"]) {
    fm <- pd$text[pd$token == "SYMBOL_FORMALS" & pd$parent == f]
    e <- pd[pd$id == f, ]
    inside <- pos(tk$line1[hit], tk$col1[hit]) >= pos(e$line1, e$col1) &
      pos(tk$line1[hit], tk$col1[hit]) <= pos(e$line2, e$col2)
    hit <- hit[!(inside & tk$text[hit] %in% fm)]
  }
  if (!length(hit)) return(code)
  lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
  hit <- hit[order(tk$line1[hit], -tk$col1[hit])]
  for (i in hit) {
    s <- lines[tk$line1[i]]
    lines[tk$line1[i]] <- paste0(substr(s, 1L, tk$col1[i] - 1L),
                                 map[[tk$text[i]]],
                                 substr(s, tk$col2[i] + 1L, nchar(s)))
  }
  paste(lines, collapse = "\n")
}

# The names R code assigns in its own scope (not in a function written in
# it): `x <- `, `x = `, `for (x in )`, and the object a replacement changes
# (`x$a <- `, `x[i] <- `, `names(x) <- ` assign x).  NA when it does not
# parse or assigns with <<- (outside whatever scope it is given).
.code_assigns <- function(code) {
  tk <- .code_tokens(code)
  if (is.null(tk) || any(tk$text %in% c("<<-", "->>"))) return(NA)
  ex <- parse(text = code, keep.source = FALSE)
  out <- character()
  # x$a, x[i], names(x), attr(x, "a"): x
  object <- function(e) {
    while (is.call(e) && length(e) > 1L) e <- e[[2L]]
    if (is.name(e) || (is.character(e) && length(e) == 1L)) as.character(e)
  }
  walk <- function(e) {
    f <- if (is.name(e[[1L]])) as.character(e[[1L]]) else ""
    if (identical(f, "function")) return(invisible())
    if (f %in% c("<-", "=") && length(e) == 3L) out <<- c(out, object(e[[2L]]))
    if (identical(f, "for")) out <<- c(out, as.character(e[[2L]]))
    a <- as.list(e)[-1L]
    for (i in seq_along(a)) if (is.call(a[[i]])) walk(a[[i]])
    invisible()
  }
  for (i in seq_along(ex)) if (is.call(ex[[i]])) walk(ex[[i]])
  unique(out)
}

# The names R code reads as objects or calls (a symbol not after `$` or
# `@`, not an argument's name)
.code_reads <- function(code) {
  tk <- .code_tokens(code)
  if (is.null(tk)) return(character())
  prev <- c("", tk$token[-nrow(tk)])
  unique(tk$text[tk$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL") &
                   !prev %in% c("'$'", "'@'")])
}

# The one name a piece of one expression assigns (`x_breaks <- ...`), else
# NULL
.code_one_target <- function(code) {
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  as <- .code_assigns(code)
  if (length(ex) == 1L && !anyNA(as) && length(as) == 1L) as
}

# R code two spaces in, one element a line: a blank line stays blank, a
# line inside a string as it is
.code_indent <- function(code) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
  pd <- tryCatch(utils::getParseData(parse(text = code, keep.source = TRUE)),
                 error = function(e) NULL)
  inside <- integer()
  s <- if (!is.null(pd)) pd[pd$token == "STR_CONST" & pd$line2 > pd$line1, , drop = FALSE]
  for (k in seq_len(NROW(s))) inside <- c(inside, seq.int(s$line1[k] + 1L, s$line2[k]))
  own <- !seq_along(lines) %in% inside
  blank <- own & !nzchar(trimws(lines))
  lines[blank] <- ""
  lines[own & !blank] <- paste0("  ", lines[own & !blank])
  lines
}

# SPEC R written into a program (A1).  The one rule: a piece is written as
# it is only when it is one expression that assigns no name but `name`, the
# one it makes; any other piece runs in a scope of its own, local({ }), and
# the program assigns its result to `name` -- the value of its last
# expression (`value = "last"`: an analysis's ARD, an analysis data) or of
# `name` at its end (`value = "name"`: a Rework's `data`, a figure step's
# `out`, a layer's `p`).  What else it assigns (`data$TRT01A <- `, `fit`,
# `cox`) stays in the piece: the program's objects are not changed.
# `binds`: the program's objects the SPEC text names otherwise
# (`c(data = "adtte_saf")`): renamed in a piece written as it is, bound in
# the scope (those it reads, not one of the same name).  `steps`: the pipe
# after it.  `name = NULL`: the piece keeps nothing.
.code_piece <- function(code, name, value = c("last", "name"), binds = character(),
                        steps = list()) {
  value <- match.arg(value)
  code <- paste(as.character(code), collapse = "\n")
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  as <- .code_assigns(code)
  steps <- Filter(Negate(is.null), steps)
  if (length(ex) == 1L && !anyNA(as) && all(as %in% name)) {
    own <- .rename_symbols(code, binds)
    # (it assigns its name: the steps after it on that name)
    if (length(as)) return(c(own, if (length(steps)) .pipe_code(name, name, steps)))
    if (value == "name") return(own)
    made <- .code_as_program(own, name, steps)
    if (!is.null(made)) return(made)
  }
  b <- binds[names(binds) %in% .code_reads(code) & names(binds) != binds]
  last <- if (length(ex)) ex[[length(ex)]]
  body <- c(if (length(b)) sprintf("  %s <- %s", names(b), b), .code_indent(code),
            if (value == "name" && !is.null(name) && !identical(last, as.name(name)))
              paste0("  ", name))
  txt <- paste(c("local({", body, "})"), collapse = "\n")
  if (is.null(name)) txt else .pipe_code(name, txt, steps)
}

# One expression written as the program's own lines (.code_piece()): the
# comments above it, the expression made `name` (through `steps`).  NULL
# when that does not read well (another expression on its first line).
.code_as_program <- function(code, name, steps) {
  ex <- tryCatch(parse(text = code, keep.source = TRUE), error = function(e) NULL)
  if (length(ex) != 1L) return(NULL)
  last <- ex[[1L]]
  sr <- attr(ex, "srcref")[[length(ex)]]
  lines <- strsplit(code, "\n", fixed = TRUE)[[1L]]
  l1 <- sr[1L]
  l2 <- sr[3L]
  # another expression before it on its line: as it is
  if (nzchar(trimws(substr(lines[l1], 1L, sr[5L] - 1L)))) return(NULL)
  seg <- lines[l1:l2]
  after <- trimws(substring(seg[length(seg)], sr[6L] + 1L))
  seg[length(seg)] <- substr(seg[length(seg)], 1L, sr[6L])
  seg[1L] <- substring(seg[1L], sr[5L])
  head <- paste(seg, collapse = "\n")
  fn <- if (is.call(last)) last[[1L]]
  plain <- is.name(last) || (is.call(last) && (is.call(fn) ||
    (is.name(fn) && grepl("^[A-Za-z.]", as.character(fn)))))
  if (!plain) head <- paste0("(", head, ")")
  # a call over several lines, its pipe going on from its last argument's
  # line: laid out as the program's own calls are (its closing bracket on a
  # line of its own); one with a comment inside stays as it is
  if (plain && is.call(last) && l2 > l1 && !grepl("#|[|]>|function|[{]", head)) {
    head <- .expr_cl(last)
  }
  # what follows it (a comment) goes above
  c(if (l1 > 1L) lines[seq_len(l1 - 1L)],
    if (nzchar(after)) after,
    if (l2 < length(lines)) lines[(l2 + 1L):length(lines)],
    .pipe_code(name, head, steps))
}

# ---- the setup ------------------------------------------------------------

# the names the setup and tflspec give (a study's code does not assign them)
.ard_helper_names <- c("set_levels", "tag_ard", "fmt_pvalue", "fmt_num", "fmt_ard",
                       "keep_stats", "save_ard", "fmt_default", "tfl_stats",
                       "set_study_levels", "drop_study_levels",
                       "complete_hierarchy", "relevel_ard", "empty_arms_na", "drop_empty_groups", "keep_min_pct", "keep_min_diff",
                       "ard_hierarchical_or_none", "ard_hierarchical_worst", "ard_risk_diff", "ard_risk_diff_each",
                       "ard_event_count",
                       "order_arms", "order_levels", "bind_items",
                       "blank_as_na", "read_csv_data", "missing_level", "tte_time", "tfl_ard_min_n",
                       "tfl_min_n", "tfl_check_groups", "tfl_check_ref", "ard_or_none", "ard_regression_checked", "ard_survdiff_pairs",
                       "drop_no_group", "post_missing_level", "listed_levels", "say_no_records",
                       "drop_unused_levels", "in_group", "level_rows", "in_group_column",
                       "ard_by_pair", "tfl_check_one_record", "tfl_check_values",
                       "ard_odds_ratio", "range_marks", "lab_grade_shift", "group_n_labels",
                       "one_record_each", "one_value_each", "range_levels", "status_levels", "ard_adjusted_means",
                       "values_one_group", "one_category", "apart_subjects", "means_apart")

# The event of a time to event, as every writer writes it: CNSR 0 is the
# event, any other value (1, 2, ... one a censoring reason) a censoring.
# `1 - CNSR` holds only while CNSR is 0 or 1.  `pkg = FALSE`: a bare
# `Surv(...)`, for a program that has attached survival or ggsurvfit.
.tte_surv <- function(time = "AVAL", censor = "CNSR", pkg = TRUE) {
  sprintf("%sSurv(%s, %s == 0)", if (pkg) "survival::" else "", time, censor)
}

# the packages an ARD program attaches (its setup's library() calls), and
# those R attaches itself: their functions without `pkg::`
.ard_pkgs <- c("cards", "dplyr")
.ard_base_pkgs <- c("stats", "utils")

# The functions an ARD program calls by name: an object never takes one of
# them (`ard_stack <- adsl |> ard_stack(...)` runs, and stops every reader)
.ard_fun_names <- function() {
  pk <- c(.ard_pkgs, "cardx", "rtfreporter")
  pk <- pk[vapply(pk, requireNamespace, NA, quietly = TRUE)]
  unique(c(.ard_helper_names, unlist(lapply(pk, getNamespaceExports))))
}

# The setup every ARD program starts with: the packages, the study's own
# functions (its key `source`), the statistics cards does not compute
# (those `used` of the company standards) and each statistic's format.
# Values only: what the programs call is cards', dplyr's and tflspec's.
.ard_common_lines <- function(used, x = NULL, helpers = NULL) {
  src <- .split_bar(.study_value(x, "source", NA))
  libs <- if (isTRUE(.ctx("plain_ns"))) "cards" else
    setdiff(.ard_pkgs, .ctx("user_attached"))
  # (the study's setup file sets it when option tflspec.study_setup is TRUE)
  rnd <- if (!isTRUE(.ctx("study_setup"))) .study_rounding(x)
  ct <- .cards_round_type(rnd)
  # (fmt_signif(), the 4s formats', rounds by rtfreporter's option)
  opts <- c(list("options"),
            if (!is.null(ct) && .signif_used(x)) list(rtfreporter.rounding = rnd),
            list(cards.round_type = ct))
  c(if (length(libs)) sprintf("library(%s)", libs),
    if (length(src)) c(
      "",
      "# the study's own analysis functions (study key `source`)",
      sprintf("source(%s)", vapply(src, .path_code, ""))),
    "",
    # the study's rounding, for cards' formats
    if (!is.null(ct)) c("# the study's rounding, for the numbers cards formats",
                        .spec_call_code(do.call(.spec_call, opts), 0L), ""),
    if (length(helpers)) c("# ---- the functions the program calls ----",
                           helpers, ""),
    .ard_helpers(used),
    # (the sets the analyses name, over fmt_default: R/format_sets.R)
    if (!is.null(x)) .fmtset_lines(.fmtsets_used(x), x$format_sets))
}

# Does a format of the ARD definition ask for significant digits (4s): an
# analysis's, a set's or a statistic's default
.signif_used <- function(x) {
  f <- as.character(c(x$analyses$formats, unlist(x$format_sets), tfl_ard_statistics()$fmt))
  any(grepl("(^|[= ])[1-9][0-9]*s( |$)", f))
}

# the computed statistics the programs use, and each statistic's format
.ard_helpers <- function(used) {
  st <- tfl_ard_statistics()
  cst <- st[st$kind == "continuous" & !is.na(st$fun) & st$statistic %in% used, ]
  dflt <- st[!duplicated(st$statistic) & !is.na(st$fmt), ]
  dflt <- stats::setNames(dflt$fmt, dflt$statistic)
  c(if (nrow(cst)) c(
      "# statistics cards does not compute itself (company standards)",
      paste("tfl_stats <-", .lay(.cl("list", stats::setNames(
        as.list(.min_n_funs(cst)), cst$statistic)),
        lead = 13L)),
      ""),
    "# each statistic's format (company standards), as cards' fmt_fun takes",
    "# it: an integer is that many decimals, label_round(1, scale = 100) a",
    "# proportion as a percent",
    paste("fmt_default <-", .lay(.cl("list", stats::setNames(
      as.list(vapply(dflt, .fmt_r, "")), names(dflt))), lead = 15L)),
    "")
}

# The statistics' functions as the setup writes them (.fun_block()); one with
# a `min_n` (the values it needs, SR1167) in tfl_min_n(): missing for fewer
# non-missing values, whatever its function does on them
.min_n_funs <- function(cst) {
  n <- if ("min_n" %in% names(cst)) trimws(as.character(cst$min_n)) else rep(NA_character_, nrow(cst))
  has <- !is.na(n) & nzchar(n)
  f <- .fun_block(cst$fun, nchar(cst$statistic) + 5L + ifelse(has, 10L, 0L))
  f[has] <- sprintf("tfl_min_n(%s, %sL)", f[has], n[has])
  f
}

# A statistic's function as the setup writes it: on its line when it fits
# in 80 characters (`lead`: what comes before it), else its body a block of
# its own, `function(x) {` ... `}` (a head with more arguments, `conf.level
# = 0.95`, as it is)
.fun_block <- function(f, lead) {
  vapply(seq_along(f), function(i) {
    head <- regmatches(f[i], regexpr("^function\\(x(, [^()]*)?\\) ", f[i]))
    if (lead[i] + nchar(f[i]) <= 78L || !length(head)) return(f[i])
    body <- trimws(substring(f[i], nchar(head) + 1L))
    if (startsWith(body, "(") && endsWith(body, ")")) {
      inner <- substr(body, 2L, nchar(body) - 1L)
      ok <- tryCatch(identical(str2lang(body)[[1L]], as.name("(")), error = function(e) FALSE)
      if (ok) body <- inner
    }
    paste0(head, "{\n  ", body, "\n}")
  }, "")
}

# ---- the formats ---------------------------------------------------------

# A format of the spec as R that cards' fmt_fun takes: an integer is that
# many decimals (cards::label_round(d)), xx.x% a proportion as a percent,
# xx.x*1000 the value times 1000 (a rate per 1,000), pvalue the program's
# fmt_pvalue(), 4s that many significant digits (rtfreporter's fmt_signif(),
# the rule a table's {mean:.4s} prints by; a missing value stays missing, as
# with cards' formats, not fmt_signif()'s "")
.fmt_r <- function(f) {
  if (identical(f, "pvalue")) return("fmt_pvalue")
  if (grepl("^[1-9][0-9]*s$", f)) {
    return(sprintf("function(x) dplyr::na_if(rtfreporter::fmt_signif(x, %sL), \"\")", sub("s$", "", f)))
  }
  scale <- if (endsWith(f, "%")) "100" else if (grepl("*", f, fixed = TRUE)) {
    sub("^[^*]*[*]", "", f)
  }
  f <- sub("(%|[*][0-9]+)$", "", f)
  d <- if (grepl("^[0-9]+$", f)) as.integer(f) else
    nchar(sub("^[^.]*[.]?", "", f))
  if (!is.null(scale)) sprintf("cards::label_round(%d, scale = %s)", d, scale) else
    sprintf("%dL", d)
}

# a name as R writes it: `AGE:sd` and the like in backquotes
.r_arg_name <- function(x) {
  ifelse(make.names(x) == x, x, encodeString(x, quote = "`"))
}

# list(mean = 2L, sd = 3L) as the arguments of a call
.fmt_list <- function(f) {
  stats::setNames(as.list(vapply(f, .fmt_r, "")), names(f))
}

# The formats an analysis's call gives cards itself, fmt_fun: each
# variable's statistics with the defaults (fmt_default) and the analysis's
# own formats over them, a variable's own (`BMIBL:sd`) over those for every
# variable -- what fmt_ard() gives the same ARD after the call.  cards
# takes a variable's list whole (a later formula does not add to an
# earlier one), so a variable with formats of its own gets every one
# again.  NULL when the call cannot say them: a format of a variable the
# call's `variables` do not name (or name as R, not by name).
.fmt_fun_arg <- function(fmt, vars) {
  if (anyNA(fmt) || !all(.fmt_ok(fmt))) return(NULL)
  own <- grepl(":", names(fmt), fixed = TRUE)
  plain <- fmt[!own]
  spec <- fmt[own]
  if (!all(sub(":.*$", "", names(spec)) %in% vars)) return(NULL)
  # a format every variable has, the same (an analysis's own in a stack,
  # given to each of its variables): one for every variable
  for (st in unique(sub("^.*:", "", names(spec)))) {
    k <- paste0(vars, ":", st)
    if (all(k %in% names(spec)) && length(unique(spec[k])) == 1L) {
      plain[st] <- spec[[k[1L]]]
      spec <- spec[!names(spec) %in% k]
    }
  }
  sv <- sub(":.*$", "", names(spec))
  one <- function(lhs, m) {
    if (length(m)) .cl(paste(lhs, "~ utils::modifyList"),
                       list("fmt_default", .cl("list", .fmt_list(m)))) else
      paste(lhs, "~ fmt_default")
  }
  # each variable's whole list (variables with the same: c(AGE, BMIBL))
  lists <- lapply(intersect(vars, sv), function(v) {
    m <- plain
    o <- spec[sv == v]
    m[sub("^.*:", "", names(o))] <- o
    m
  })
  key <- vapply(lists, function(m) paste(names(m), m, sep = "=", collapse = "|"), "")
  vs <- intersect(vars, sv)
  parts <- c(list(one("everything()", plain)),
             lapply(unique(key), function(k) {
               v <- .r_arg_name(vs[key == k])
               one(if (length(v) > 1L) sprintf("c(%s)", paste(v, collapse = ", ")) else v,
                   lists[[match(k, key)]])
             }))
  if (length(parts) == 1L) parts[[1L]] else .cl("list", parts)
}

# A method's column of the catalog `keys` (its row `k`): "" when `k` names
# no row; a catalog with no such column (a company's older one) keeps the
# core series' value for its method (.series_part())
.method_col <- function(keys, k, col) {
  if (is.na(k)) return("")
  v <- if (col %in% names(keys)) keys[[col]][k] else {
    b <- .series_part("methods")
    b[[col]][match(keys$method[k], b$method)]
  }
  v <- as.character(v)
  if (length(v) != 1L || is.na(v)) "" else trimws(v)
}

# Is a method's yes-or-no column (`blank_as_missing`, SR0923) yes?
.method_says <- function(keys, k, col) toupper(.method_col(keys, k, col)) %in% c("TRUE", "YES")

# A method's form (SR0924): its `form` -- "subjects" (the subjects with a
# record), "code" (its row's R code) -- else the one a call written in
# brackets names ("(subjects)"); "" a method that calls its function
.method_form <- function(keys, k, fn) {
  f <- .method_col(keys, k, "form")
  if (nzchar(f)) return(f)
  m <- regmatches(fn, regexec("^\\((.+)\\)$", fn))[[1L]]
  if (length(m)) m[2L] else ""
}

# An ARD function's column of the function catalog (functions.csv:
# `shape`, SR0921; `program_call`, the function a report program calls
# instead, SR0922, or ard_or_none, the helper it passes it to): "" when it
# has none
.ard_fn_col <- function(fn, col) {
  fns <- .ard_catalog_rows("functions.csv", "tflspec.ard_functions", "call")
  v <- if (col %in% names(fns)) fns[[col]][match(fn, fns$call)]
  if (length(v) != 1L || is.na(v)) "" else v
}

# An analysis's fmt_fun, or NULL when its formats go after the call: its
# function takes no fmt_fun (cardx's tests and models, a study's own,
# code), its `args` gives one itself, or `post` changes the ARD after it.
.call_fmt_fun <- function(r, keys, given, fmt) {
  k <- .method_key(r$method, keys)
  fn <- if (is.na(k)) r$method else keys$call[k]
  if (!.takes_fmt_fun(fn, .method_form(keys, k, fn)) || any(c("fmt_fun", "fmt_fn") %in% given) ||
      !is.na(r$post)) return(NULL)
  vars <- if (identical(.method_form(keys, k, fn), "subjects")) {
    if (length(.split_bar(r$variables))) .split_bar(r$variables)[1L] else
      make.names(r$analysis_id)
  } else if (fn %in% .fmt_fun_every) character() else .split_bar(r$variables)
  fs <- attr(fmt, "fmtsets")
  if (!is.null(fs)) return(.fmtset_fun_arg(fs, vars))
  .fmt_fun_arg(fmt, vars)
}

# Functions whose fmt_fun is for every variable only: ard_hierarchical()
# formats a column of its own (a variable's formula finds no AEDECOD), and
# ard_tabulate_rows() has no variables.  A variable's own format: after.
.fmt_fun_every <- c("cards::ard_hierarchical", "cards::ard_hierarchical_count",
                    "cards::ard_tabulate_rows")

# The step that formats the ARD: formatted in the call, its stat_fmt filled
# (cards::apply_fmt_fun()); or formatted after it (fmt_ard(), the defaults
# and `fmt`)
.fmt_step <- function(fmt, in_call, skip = NULL) {
  if (in_call && is.null(skip)) return("cards::apply_fmt_fun()")
  formats <- if (length(fmt)) {
    .cl("utils::modifyList", list("fmt_default", .cl("list", .fmt_list(fmt))))
  } else "fmt_default"
  .cl("fmt_ard", c(list(formats),
                            if (length(skip)) list(skip = .cl("c", q(skip)))))
}

# An analysis's formats (.analysis_fmt(): its method's, its own over
# them, a set it names opened) with a parameter's own
# (PARAMCD:AUCLST:mean=2) taken off first: the steps after the format step
# (.fmt_param_split())
.analysis_fmt_param <- function(r, keys, x, k) {
  f0 <- .parse_formats(r$formats)
  pf <- .fmt_param_split(f0, r)
  if (!identical(pf$fmt, f0)) {
    r$formats <- if (length(pf$fmt)) paste(names(pf$fmt), pf$fmt, sep = "=", collapse = " | ") else NA_character_
  }
  list(fmt = .analysis_fmt(r, keys, x, k), steps = pf$steps)
}

# An analysis's formats split into those of its statistics and variables
# (`mean`, `AGE:sd`) and a parameter's own (SR1186, canon 2026-11-18).  A
# parameter's own is a nested key of the YAML (`{AUCLST: {mean: 2}}`),
# `PARAMCD:AUCLST:mean` in the text (tfl_formats()); a flat key `X:stat`
# is always the variable X's.  When the analysis's by has PARAMCD, a
# parameter's own is a step after the format step, a statistic and
# parameter each, cards::update_ard_fmt_fun(stat_names = "mean", fmt_fun =
# 2L, filter = sapply(group2_level, as.character) %in% "AUCLST") (its group
# the place of PARAMCD in by; as text, for a level is a factor when the
# parameter has a code list, which `==` on the list compares by its
# number); the ARD is formatted again after them (.post_fmt_split()).  When it
# has not, the nested key stays a variable's own (`AUCLST:mean`).  `fmt`:
# the rest; `steps`: those steps, as text.
.fmt_param_split <- function(fmt, r) {
  re <- "^PARAMCD:([^:]+):([^:]+)$"
  par <- grepl(re, names(fmt))
  if (!any(par)) return(list(fmt = fmt, steps = list()))
  key <- sub(re, "\\1", names(fmt))
  stat <- sub(re, "\\2", names(fmt))
  pos <- match("PARAMCD", .split_bar(r$by))
  if (is.na(pos)) {
    names(fmt)[par] <- paste0(key[par], ":", stat[par])
    return(list(fmt = fmt, steps = list()))
  }
  steps <- lapply(which(par), function(i) sprintf(
    "cards::update_ard_fmt_fun(stat_names = %s, fmt_fun = %s, filter = sapply(group%d_level, as.character) %%in%% %s)",
    q(stat[i]), .fmt_r(fmt[[i]]), pos, q(key[i])))
  list(fmt = fmt[!par], steps = unname(steps))
}

# The formats of an analysis inside ard_stack(), ard_strata() or
# ard_pairwise(), or of that call itself: a nested key is a variable's own.
# A parameter's own (PARAMCD in `by`, the cells of the groups) is not for
# these calls -- their ARD is several analyses' --: it stops, to be an
# analysis of its own.
.wrapper_formats <- function(r, by, output_id) {
  f0 <- .parse_formats(r$formats)
  by <- unlist(lapply(by, .split_bar))
  pf <- .fmt_param_split(f0, list(by = if ("PARAMCD" %in% by) "PARAMCD" else NA))
  if (length(pf$steps)) {
    .ard_stop(sprintf(paste(
      "%s / %s: formats: a parameter's own formats ({<PARAMCD value>: {statistic: format}})",
      "are not for an analysis of a stack, of subgroups or of pairs; write it as an analysis of its own."),
      output_id, r$analysis_id))
  }
  if (identical(pf$fmt, f0)) r$formats else paste(names(pf$fmt), pf$fmt, sep = "=", collapse = " | ")
}

# A `post` step that sets statistics' formats (cards::update_ard_fmt_fun():
# a format for some rows, `filter = group1_level == "Drug X"`) goes after
# the format step, which gives every statistic its format (the defaults,
# the formats column), and the ARD is formatted again
# (cards::apply_fmt_fun(replace = TRUE)): before it, the defaults would
# win.  So does the format of a statistic a step adds
# (cards::add_calculated_row(stat_name = "se", fmt_fun = 2L)): the step
# stays where it is, and its format is said again after the format step.
# The steps before the format step (`before`) and after it (`after`).
.post_fmt_split <- function(steps) {
  fn_of <- function(e) if (is.call(e)) paste(deparse(e[[1L]]), collapse = "") else ""
  calls <- lapply(steps, function(s)
    if (is.character(s)) tryCatch(str2lang(s), error = function(err) NULL))
  fns <- vapply(calls, fn_of, "")
  is_fmt <- fns %in% c("cards::update_ard_fmt_fun", "update_ard_fmt_fun")
  # (in the pipe, the ARD is the call's first argument)
  calc <- function(expr, stat_name, by, stat_label, fmt_fun) NULL
  again <- list()
  for (i in which(fns %in% c("cards::add_calculated_row", "add_calculated_row"))) {
    e <- calls[[i]]
    m <- tryCatch(match.call(calc, e), error = function(err) NULL)
    if (is.null(m) || is.null(m$fmt_fun) || is.null(m$stat_name)) next
    again[[length(again) + 1L]] <- sprintf(
      "cards::update_ard_fmt_fun(stat_names = %s, fmt_fun = %s)",
      paste(deparse(m$stat_name, width.cutoff = 500L), collapse = " "),
      paste(deparse(m$fmt_fun, width.cutoff = 500L), collapse = " "))
  }
  after <- c(again, steps[is_fmt])
  list(before = steps[!is_fmt],
       after = if (length(after)) c(after, list("cards::apply_fmt_fun(replace = TRUE)")))
}

# The step that tags the ARD: tag_ard(output_id, "ID", population = "SAF"),
# with the analyses a stack runs and their variables
.tag_step <- function(analysis_id, population_id, analyses = NULL) {
  .cl("tag_ard", c(
    list("report_id", q(analysis_id)),
    if (!is.na(population_id)) list(population = q(population_id)),
    if (length(analyses)) list(analyses = .cl("list", lapply(analyses, .c_str)))))
}

# ---- the analyses --------------------------------------------------------

.vars <- function(x) {
  v <- .split_bar(x)
  if (!length(v)) return(NULL)
  if (length(v) == 1L) v else sprintf("c(%s)", paste(v, collapse = ", "))
}

# The denominator column's words: the analysis set, or cards' own
.den_words <- c("population", "row", "column", "cell")

# The denominator column as R: `population` (the analysis set), "row" /
# "column" / "cell" (cards' percentages within a row, a column, of the
# whole), a population (its analysis set), a dataset (its records of the
# analysis set's subjects), or numbers given: one (every column's N) or
# one a value of the analysis's by (`c("Drug X" = 86, "Placebo" = 85)`),
# that many subjects of each value -- a data cards counts the subjects of,
# by the by, as it counts a population's
.den_code <- function(den, x, pop, subj, population = "population", by = NA, r = NULL) {
  if (is.null(den) || is.na(den)) {
    # (the method's own `denominator = population`, of a set with several rows a subject)
    keys <- if (!is.null(r) && !identical(population, "NULL")) tfl_ard_methods()
    k <- if (!is.null(keys)) .method_key(r$method, keys) else NA
    if (is.na(k) || !grepl("denominator = population", keys$defaults[k], fixed = TRUE) ||
        .pop_one_row(x, r$population_id) || !.counts_subjects(x, r, subj)) return(NULL)
    den <- "population"
  }
  # (where subjects are counted, `r`: a data that may have several rows a subject
  # is read as its subjects, each once in a group)
  g <- if (!is.null(r)) c(.split_bar(by), .split_bar(r$strata %||% NA), .split_bar(r[["shown_by"]] %||% NA))
  subjects <- !is.null(r) && .counts_subjects(x, r, subj)
  of <- function(obj, one) if (!subjects || one) obj else .adata_distinct(obj, subj, g)
  if (den == "population") return(if (identical(population, "NULL")) population else of(population, .pop_one_row(x, r$population_id)))
  if (den %in% .den_words) return(q(den))
  if (den %in% .objects_sheet(x)$object_id) return(den)
  num <- .den_numbers(den)
  if (!is.null(num)) {
    if (is.null(names(num))) return(sprintf("%dL", num))
    b <- .split_bar(by)
    if (length(b) != 1L) return(NULL)
    return(sprintf("data.frame(%s = rep(%s, %s), %s = seq_len(%dL))",
                   b, .lay(.c_str(names(num)), width = Inf), .lay(.cl("c", as.list(sprintf("%dL", num))), width = Inf),
                   subj, sum(num)))
  }
  if (den %in% x$populations$population_id) return(of(paste0("pop_", .r_name(den)), .pop_one_row(x, den)))
  if (den %in% x$analysis_data$data_id) return(of(den, .adata_one_row(x$analysis_data, den, subj, g)))
  obj <- .r_name(den)
  of(if (is.null(pop)) obj else
    sprintf("dplyr::inner_join(%s, dplyr::select(%s, %s), by = %s, relationship = \"many-to-one\")",
            obj, population, subj, q(subj)), toupper(den) %in% .subject_data())
}

# Does the item `r` count subjects?  Its method does (`subjects`, the nested
# counts and the worst level, which take the subject key), it is the headings'
# N, or its own data has one row a subject.  Any other counts records, and is
# divided by records
.counts_subjects <- function(x, r, subj) {
  keys <- tfl_ard_methods()
  k <- .method_key(r$method, keys)
  identical(.method_form(keys, k, if (is.na(k)) r$method else keys$call[k]), "subjects") ||
    identical(as.character(r$analysis_id), .bign_id) ||
    (!is.na(k) && grepl("<id>", keys$defaults[k], fixed = TRUE)) ||
    .item_one_row(x, r, subj, c(.split_bar(r$by), .split_bar(r$strata %||% NA)))
}

# A denominator of numbers: one whole number (`86`), or whole numbers
# named by the values of the by (`c("Drug X" = 86, "Placebo" = 85)`, a
# YAML map `{Drug X: 86, Placebo: 85}` read as that).  The numbers (named
# or not), or NULL when the text is not one; `NA` when it is written as a
# vector of numbers but is not one (a name missing, a number not whole).
.den_numbers <- function(den) {
  if (is.null(den) || length(den) != 1L || is.na(den)) return(NULL)
  t <- trimws(den)
  if (grepl("^[0-9]+$", t)) return(as.integer(t))
  if (!grepl("^c\\s*\\(", t)) return(NULL)
  e <- tryCatch(str2lang(t), error = function(e) NULL)
  if (!is.call(e) || !identical(e[[1L]], as.name("c")) || length(e) < 2L) return(NA)
  args <- as.list(e)[-1L]
  nm <- names(args)
  ok <- !is.null(nm) && all(nzchar(nm)) && !anyDuplicated(nm) &&
    all(vapply(args, function(v) is.numeric(v) && length(v) == 1L && !is.na(v) &&
                 v >= 0 && v == round(v), NA))
  if (!ok) return(NA)
  stats::setNames(as.integer(unlist(args)), nm)
}

# A YAML denominator as the sheet's cell: a map of numbers by the by's
# values (`{Drug X: 86, Placebo: 85}`) as `c("Drug X" = 86, "Placebo" =
# 85)`; anything else as it is
.den_cell <- function(v) {
  if (is.list(v) && !is.null(names(v)) && length(v) &&
      all(vapply(v, function(z) is.numeric(z) && length(z) == 1L, NA))) v <- unlist(v)
  if (is.numeric(v) && !is.null(names(v))) {
    return(sprintf("c(%s)", paste(sprintf("%s = %s", q(names(v)),
                                          format(v, scientific = FALSE, trim = TRUE)),
                                  collapse = ", ")))
  }
  v
}

# A denominator cell as YAML writes it: numbers by value a map, one number
# a number, anything else the text
.den_yaml <- function(v) {
  n <- .den_numbers(v)
  if (is.null(n) || (length(n) == 1L && is.na(n))) return(v)
  if (is.null(names(n))) n else as.list(n)
}

# Does a denominator count subjects of a data (a population, a dataset, an
# analysis data), so the numerator needs its groups?  (Not "row" / "column"
# / "cell": cards' percentages of the table itself)
.den_counts <- function(den) {
  !is.null(den) && length(den) == 1L && !is.na(den) && !den %in% .den_words[-1L]
}

# The subject-level columns an analysis's records take from its subjects'
# data: its by and strata, when it has a denominator (its own, one in its
# `args`, or its method's: the hierarchical counts' population) -- the
# denominator counts by them, so the records must have its values
.den_needs <- function(r, keys) {
  k <- .method_key(r$method, keys)
  den <- .den_counts(r$denominator %||% NA) ||
    "denominator" %in% tryCatch(.args_given(r$args %||% NA),
                                error = function(e) character()) ||
    (!is.na(k) && grepl("denominator", keys$defaults[k], fixed = TRUE))
  if (!den) return(character())
  unique(unlist(lapply(c(r$by, r$strata %||% NA), .split_bar)))
}

# The target subjects: records joined to their subjects' data `pop`, one
# inner_join (never a semi_join): the records drop the columns `take` (the
# subjects' data has them: its values replace the records' own), then the
# join keeps the records of `pop`'s subjects and carries `take`;
# `relationship` asserts `pop` has one row a subject.  With no column to take
# the join is by the subject alone.  `by`: the columns it joins by (a data
# row's `subjects_by`, spec 1-10-3-2), the subject key when not given.
# `many`: the subjects' data may have several rows a subject, one a group
# (.own_groups(); checked where it is made, one_row_a_group()).
.subjects_join <- function(pop, subj, take = character(), soft = character(), by = subj, many = FALSE) {
  subj <- by
  take <- setdiff(unique(take), subj)
  soft <- setdiff(unique(soft), c(subj, take))
  # (`soft`: a stratum that may be the records' own, not the subjects' -- the
  # generator does not know the subjects' columns: what `pop` has of it
  # replaces the records', what it has not leaves them)
  drop <- if (length(soft)) {
    sprintf("dplyr::select(-dplyr::any_of(names(dplyr::select(%s, dplyr::any_of(%s)))))", pop,
            .lay(.c_str(c(take, soft)), width = Inf))
  } else if (length(take)) sprintf("dplyr::select(-dplyr::any_of(%s))", .lay(.c_str(take), width = Inf))
  keep <- c(subj, take, if (length(soft)) sprintf("dplyr::any_of(%s)", .lay(.c_str(soft), width = Inf)))
  c(drop,
    sprintf("dplyr::inner_join(dplyr::select(%s, %s), by = %s, relationship = \"%s\")",
            pop, paste(keep, collapse = ", "), .lay(.c_str(subj), width = Inf),
            if (many) "many-to-many" else "many-to-one"))
}

# The statistics an analysis asks for, as the `statistic` argument of its
# call.  `level`: the item's `conf.level` (its text), given to the computed
# statistics that take one (.level_stats(), SR1241); the functions' own
# default is written as none.
.stat_arg <- function(method, stats, level = NULL) {
  s <- .split_bar(stats)
  if (!length(s)) return(NULL)
  switch(method,
    continuous = {
      # cards' own statistics and those computed by tfl_stats, in the
      # order asked
      of <- ifelse(s %in% .computed_stats(), "computed", "cards")
      if (!is.null(level)) of[s %in% .level_stats(but = level)] <- "level"
      run <- cumsum(c(TRUE, of[-1L] != of[-length(of)]))
      parts <- lapply(split(seq_along(s), run), function(i) {
        if (of[i[1L]] == "cards") return(.cl("cards::continuous_summary_fns", list(.cl("c", q(s[i])))))
        mine <- sprintf("tfl_stats[%s]", .lay(.c_str(s[i]), width = Inf))
        if (of[i[1L]] == "computed") return(mine)
        .cl("purrr::map", list(mine, "purrr::partial", conf.level = level))
      })
      if (length(parts) == 1L) {
        p <- parts[[1L]]
        if (is.character(p)) paste("~", p) else .cl(paste("~", p$fn), p$args)
      } else .cl("~ c", unname(parts))
    },
    categorical = ,
    missing = .cl("~ c", q(s)),
    NULL)
}

# The call an analysis row stands for (.cl()), on `data`, of `population`.
# What the row writes itself (its args, its code) names them `data` and
# `population`: written as the program's names.  A `custom` row: its code.
.analysis_node <- function(r, keys, subj, has, den = NULL, data = "data",
                           population = "population", fmt_fun = NULL,
                           program = TRUE, codelists = NULL) {
  m <- r$method
  k <- .method_key(m, keys)
  fn <- if (is.na(k)) m else keys$call[k]
  kind <- if (is.na(k)) "" else keys$kind[k]
  stats <- if (!is.na(r$statistics)) r$statistics else if (!is.na(k) &&
    nzchar(keys$statistics[k])) keys$statistics[k] else NA
  map <- c(data = data %||% "data", population = population)
  own_r <- function(txt) .rename_symbols(txt, map)
  form <- .method_form(keys, k, fn)
  if (identical(form, "code")) return(own_r(r$code))
  by <- .vars(r$by)
  vars <- .vars(r$variables)
  # optional: the variables the data has, of these (a template's default)
  if (!is.null(vars) && isTRUE(.ard_yes(r$optional %||% NA))) {
    vars <- sprintf("cards::any_of(%s)", .lay(.c_str(.split_bar(r$variables)), width = Inf))
  }
  strata <- .vars(r$strata)
  # (a confidence level the asked statistics take is theirs, not the call's)
  level <- if (identical(kind, "continuous")) .stats_level(stats, r$args)
  args <- .split_args(r$args)
  if (!is.null(level)) args <- args[!grepl("^conf\\.level\\s*=", args)]
  user <- as.list(vapply(args, own_r, ""))
  own <- c(if (!is.null(strata)) list(strata = strata),
           if (!is.null(den)) list(denominator = den))
  st <- if (!has("statistic")) .stat_arg(if (identical(form, "subjects"))
    "categorical" else kind, stats, level)
  if (identical(form, "subjects")) {
    flag <- if (length(.split_bar(r$variables))) .split_bar(r$variables)[1L] else
      make.names(r$analysis_id)
    # (a program's call through ard_or_none(): the ARD of no subjects, too,
    # SR1272)
    none <- isTRUE(program) && !is.null(data) && !identical(data, "NULL")
    return(.cl(if (none) "ard_or_none" else "cards::ard_tabulate_value", c(
      if (none) list("cards::ard_tabulate_value"),
      if (!is.null(by)) list(by = by),
      list(variables = flag, value = sprintf("list(%s = TRUE)", flag)),
      if (!is.null(st)) list(statistic = st), own, unname(user),
      if (!is.null(fmt_fun)) list(fmt_fun = fmt_fun))))
  }
  # the keyword's own arguments, each unless the row's args gives it
  dflt <- if (!is.na(k) && nzchar(keys$defaults[k])) {
    # (call arguments: a nested list(...) keeps its commas)
    d <- .split_args(gsub("<id>", subj, keys$defaults[k], fixed = TRUE))
    d <- d[!vapply(sub("\\s*=.*$", "", d), has, NA)]
    if (!is.null(den)) d <- d[!grepl("^denominator\\s*=", d)]
    # a model written in `x` (x = survival::survfit(...)) is the author's own
    # R call: the method's model arguments are not added to it
    if (has("x")) d <- d[!grepl("^method\\.args\\s*=", d)]
    gsub("\\bpopulation\\b", population, d, perl = TRUE)
  }
  first <- .data_arg(fn, has)
  # (a categorical analysis counts a blank text value as missing, not as a
  # category: the program only, the ARS model shows the call itself)
  # (not in a stack, whose children have no data of their own)
  if (!is.null(first)) first <- if (isTRUE(program) && .method_says(keys, k, "blank_as_missing") &&
                                     is.character(data) && length(data) == 1L && nzchar(data) &&
                                     !identical(data, "NULL")) {
    .blank_as_na(data, .unlisted_vars(r, codelists), keep = .missing_keep(r))
  } else data
  # (a denominator of numbers per group has no group for a subject with no
  # `by` value: that subject is out of the count, as of the Total's)
  if (!is.null(first) && !is.null(by) && !is.null(names(.den_numbers(r$denominator))) &&
        !identical(first, "NULL") && !identical(first, ".x")) {
    first <- .cl("dplyr::filter", c(list(first), .by_shown_step(r$by)$args))
  }
  # a program's nested counts: through the study helper that makes the ARD
  # of no records too (cards stops on none), and a model from a formula through
  # the one that gives no estimate where a term has no reference (SR1374); the
  # call as ARS shows it: cards'.  A model written in `x` is the author's own
  instead <- .ard_fn_col(fn, "program_call")
  # (ard_or_none: the helper takes the function itself, below)
  around <- identical(instead, "ard_or_none")
  call_as <- if (isTRUE(program) && nzchar(instead) && !around && !has("x")) instead else fn
  # (a nested count split by the worst level: the worst helper itself, so
  # a program without one does not carry it)
  if (isTRUE(program) && identical(instead, "ard_hierarchical_or_none") &&
        "worst" %in% .args_given(r$args)) call_as <- "ard_hierarchical_worst"
  # a method that needs values in a group (`min_n`, SR1167): the program
  # calls it through tfl_ard_min_n(), which gives a group with fewer values
  # missing statistics instead of the method's error (the ARS model shows
  # the call itself)
  min_n <- .method_col(keys, k, "min_n")
  guard <- isTRUE(program) && nzchar(min_n) && !is.na(suppressWarnings(as.integer(min_n)))
  # a summary or a count in a program: through ard_or_none(), which makes
  # the ARD of no records too (cards stops on some: SR1272-SR1274); not a
  # call of its own helper, nor a stack's part (no data of its own), nor
  # a call in ard_strata()'s .f (.x, the records of one stratum)
  none <- isTRUE(program) && !guard &&
    (if (nzchar(instead)) around && !has("x") else kind %in% c("continuous", "categorical", "missing")) &&
    !is.null(first) && !identical(first, "NULL") && !identical(first, ".x")
  .cl(if (guard) "tfl_ard_min_n" else if (none) "ard_or_none" else call_as, c(
    if (inherits(first, "tfl_cl")) list(first) else as.list(first),
    if (guard) list(call_as, min_n = paste0(as.integer(min_n), "L")),
    if (none) list(call_as),
    if (!is.null(by)) list(by = by),
    if (!identical(.ard_fn_col(fn, "shape"), "data") && !is.null(vars))
      list(variables = vars),
    own,
    if (!is.null(st)) list(statistic = st),
    as.list(dflt),
    unname(user),
    if (!is.null(fmt_fun)) list(fmt_fun = fmt_fun)))
}

# `data` with its blank text values missing: an .xpt holds "" for a missing
# value, and cards counts it as a category of its own (its n on the
# variable's heading row, in the denominators).  Only the data a categorical
# analysis counts: a listing shows "" as blank, and a condition on "" in
# a data step still reads it.
# A category variable that is a factor and has no code list loses the levels
# the analysed data has no value of (order_levels() gave it every value of
# the whole dataset, by its numeric pair): as a text column, it prints no
# row for a value the population and the filters left out.  A code list's
# variable keeps its levels (its zero row), as the arms do.
# A factor's own level that is the item's missing_row label stays (SR1378:
# "if the ARD has a Missing item it is printed"), with 0 when no record has
# it; `keep` is that label, NULL when the item has no missing row.
.blank_as_na <- function(data, drop = NULL, keep = NULL) {
  .cl("dplyr::mutate", c(list(data, .blank_across()),
                         if (length(drop)) list(.drop_across(drop, keep))))
}

# The label of the item's missing row, NULL without one
.missing_keep <- function(r) {
  if (!isTRUE(.ard_yes(.item_cell(r, "missing_row")))) return(NULL)
  lab <- .item_cell(r, "missing_label")
  if (is.na(lab)) "Missing" else lab
}

# The row's variables with no code list (`codelists`: the list of its
# report, named by variable), the arms apart, and the columns a template makes
# (tfl_...: their levels are the rows the report asks for, a level no record
# has too, SR1417)
.unlisted_vars <- function(r, codelists = NULL) {
  v <- unique(.split_bar(r$variables))
  setdiff(v[!grepl("^(TRT|ARM|ACTARM|tfl_)", v)], names(codelists))
}

.drop_across <- function(vars, keep = NULL) {
  .cl("dplyr::across", list(
    paste(.lay(.cl("dplyr::any_of", list(.c_str(vars))), width = Inf),
          "& dplyr::where(is.factor)"),
    if (is.null(keep)) "droplevels" else sprintf("~ drop_unused_levels(.x, %s)", q(keep))))
}

.blank_across <- function() {
  .cl("dplyr::across", list(.cl("dplyr::where", list("is.character")),
                            "~ dplyr::na_if(.x, \"\")"))
}

# Is `x` the first argument .blank_as_na() writes for `data`?  (A call that
# went through the call list and back has lost nothing but its class marks.)
# The head is a mutate of the data with the blank step first, then the drop
# of the unused levels when it has one.
.is_blank_head <- function(x, data) {
  inherits(x, "tfl_cl") && identical(x$fn, "dplyr::mutate") && length(x$args) >= 2L &&
    identical(x$args[[1L]], data) &&
    identical(.lay(x$args[[2L]], width = Inf), .lay(.blank_across(), width = Inf)) &&
    (length(x$args) == 2L || (length(x$args) == 3L &&
       startsWith(.lay(x$args[[3L]], width = Inf), "dplyr::across(dplyr::any_of(")))
}

# The head's step after its data: the mutate's own arguments
.blank_head_step <- function(x) .cl("dplyr::mutate", x$args[-1L])

# The call as code (the ARS model shows it)
.analysis_body <- function(r, keys, subj, has, den = NULL, data = "data",
                           population = "population", fmt_fun = NULL) {
  .lay(.analysis_node(r, keys, subj, has, den, data, population, fmt_fun,
                      program = FALSE))
}

# ---- the data ------------------------------------------------------------

# `obj` made from `src` by `steps` (calls without their data:
# "dplyr::filter(X)", "dplyr::mutate(A = B)", the code lists' step) in one
# statement, the way a person writes it: no step, `obj <- src`; one step on
# a name, `obj <- dplyr::filter(src, X)`; else a pipe, a step a line
.make_code <- function(obj, src, steps) {
  steps <- steps[!is.na(steps) & nzchar(steps)]
  if (!length(steps)) return(sprintf("%s <- %s", obj, src))
  st <- lapply(steps, .step_cl)
  if (length(steps) == 1L && grepl("^[A-Za-z.][A-Za-z0-9._]*$", src) &&
      !identical(steps[[1L]], .levels_step)) {
    s1 <- st[[1L]]
    if (inherits(s1, "tfl_cl")) {
      to <- paste0(obj, " <- ")
      return(paste0(to, .lay(.cl(s1$fn, c(list(src), s1$args)), lead = nchar(to))))
    }
    s <- steps[[1L]]
    # (a step that is not a plain call, f(...): piped as it is)
    if (!grepl("^[A-Za-z.][A-Za-z0-9._:]*\\(.*\\)$", s)) {
      return(sprintf("%s <- %s |> %s", obj, src, s))
    }
    inner <- sub("^[^(]*\\((.*)\\)$", "\\1", s)
    fn <- sub("\\(.*$", "", s)
    return(sprintf("%s <- %s(%s%s)", obj, fn, src, if (nzchar(inner)) paste0(", ", inner) else ""))
  }
  if (length(steps) == 1L && !inherits(st[[1L]], "tfl_cl")) {
    return(sprintf("%s <- %s |> %s", obj, src, steps[[1L]]))
  }
  .pipe_code(obj, src, st)
}

# A step as written ("dplyr::filter(A & B)") as a call to lay out: a
# filter()'s conditions joined by `&` become its arguments, one each (the
# dplyr idiom); a step longer than a line is laid out an argument a line.
# A short step, and one that does not read as R, stay as they are.
.step_cl <- function(s) {
  if (identical(s, .levels_step)) return(s)
  e <- tryCatch(str2lang(s), error = function(err) NULL)
  if (!is.call(e)) return(s)
  fn <- paste(deparse(e[[1L]]), collapse = "")
  is_filter <- fn %in% c("filter", "dplyr::filter")
  unnamed <- is.null(names(e)) || !nzchar(names(e)[2L])
  if (is_filter && length(e) == 2L && unnamed &&
      .and_parts_n(e[[2L]]) > 1L) {
    return(.cl(fn, lapply(.and_parts(e[[2L]]), .expr_text)))
  }
  if (nchar(s) <= 76L) return(s)
  .expr_cl(e)
}

# a condition `A & B & C` as its parts (a part in brackets stays one)
.and_parts <- function(e) {
  if (is.call(e) && identical(e[[1L]], as.name("&"))) {
    return(c(.and_parts(e[[2L]]), .and_parts(e[[3L]])))
  }
  list(e)
}
.and_parts_n <- function(e) length(.and_parts(e))

# an expression as one line of R
.expr_text <- function(e) {
  # a one-sided formula as a person writes it: `~ x`, not `~x`
  if (is.call(e) && identical(e[[1L]], as.name("~")) && length(e) == 2L) {
    return(paste("~", .expr_text(e[[2L]])))
  }
  paste(deparse(e, width.cutoff = 500L), collapse = " ")
}

# An R expression as a call to lay out (.cl()): a function's arguments laid
# out in turn; an operator, a formula, a name or a value as it reads
.expr_cl <- function(e) {
  if (!is.call(e)) return(.expr_text(e))
  fn <- paste(deparse(e[[1L]]), collapse = "")
  # (R's own syntax -- if / else, for, while, function -- is not a call to
  # lay out: `if (a) b else c`, never `if(a, b, c)`)
  if (!grepl("^([A-Za-z.][A-Za-z0-9._]*::)?[A-Za-z.][A-Za-z0-9._]*$", fn) ||
      fn %in% c("if", "for", "while", "repeat", "function")) {
    return(.expr_text(e))
  }
  args <- as.list(e)[-1L]
  .cl(fn, lapply(args, .expr_cl))
}

# the code lists' step: a mark, until the report's lists are known
# (.levels_call() takes its place)
.levels_step <- "set_levels(.codelists.)"

# a code list's variable in the program: cl_<variable> (a program's
# variable is never a data's or an ARD's column)
.cl_name <- function(v) paste0("cl_", gsub("[^a-z0-9]+", "_", tolower(v)))

# The report's code lists at its program's head: `cl_sex <- c(F =
# "Female", M = "Male")`, each code (a name) and its label -- the label the
# table plan applies, in a report program; a list without labels, its
# values -- what the ARD program has, codes only (.codelist_codes_only())
.codelists_lines <- function(levels) {
  nm <- function(v) ifelse(make.names(v) == v, v, q(v))
  unlist(lapply(names(levels), function(v) {
    cl <- levels[[v]]
    to <- .cl_name(v)
    if (is.null(names(cl)) && length(cl) == 1L) return(paste(to, "<-", q(cl)))
    items <- if (is.null(names(cl))) q(cl) else
      paste(nm(names(cl)), "=", q(unname(cl)))
    paste(to, "<-", .lay(.cl("c", as.list(items)), lead = nchar(to) + 4L))
  }))
}

# The code lists' lines of a program: the ones the report wrote under `head`
# (and `note`, its lines under it), the study's own taken by a variable's name
# -- attribute `open` -- under theirs (SR1546): listed values first
.codelists_block <- function(levels, head, note = NULL) {
  open <- vapply(levels, function(cl) isTRUE(attr(cl, "open")), NA)
  c(if (any(!open)) c(head, note, .codelists_lines(levels[!open])),
    if (any(!open) && any(open)) "",
    if (any(open)) c("# ---- the study's code lists of these columns (spec/defaults.yml): listed values first ----",
                     "# (a value a list lacks comes after them; tfl_check_spec() says which)",
                     .codelists_lines(levels[open])),
    "")
}

# The code lists' head of a program: a heading, a line, `cl_<variable>`
.codelists_head <- function(levels) {
  .codelists_block(levels, "# ---- code lists: each value in its order, as it is in the data ----",
                   "# (a value a list does not have stops the program: add it to the list)")
}

# The step that puts the report's code lists on a data:
# set_levels(SEX = cl_sex, ...), laid out as a step of a pipe
# (`narrow`: a variable's expression, the list narrowed -- `cl_x[c("A")]` --
# in place of its `cl_<variable>`)
# (a list the report did not write, taken by the variable's name -- attribute
# `open` -- goes in set_study_levels(): a value it lacks does not stop)
.levels_call <- function(levels, narrow = list()) {
  args <- stats::setNames(as.list(.cl_name(names(levels))), names(levels))
  for (v in intersect(names(narrow), names(args))) args[[v]] <- narrow[[v]]
  open <- vapply(levels, function(cl) isTRUE(attr(cl, "open")), NA)
  one <- function(fn, a) gsub("\n", "\n  ", .lay(.cl(fn, a), lead = 2L), fixed = TRUE)
  steps <- c(if (any(!open)) one("set_levels", args[!open]),
             if (any(open)) one("set_study_levels", args[open]))
  paste(steps, collapse = " |>\n  ")
}

# a report's code (`code`) with the mark of the code lists' step replaced, in
# each data by the lists as that data's filter leaves them (.def_narrowing()).
# An item's or a visit's listed value the data have no record of is no row
# (SR1548): that goes after the data's last step, as any step of it (`then`)
# may take records away
.levels_put <- function(code, levels) {
  if (!length(levels)) return(code)
  gone <- names(levels)[vapply(levels, function(cl) isTRUE(attr(cl, "drop_empty")), NA)]
  for (k in which(grepl(.levels_step, code, fixed = TRUE))) {
    at <- regexpr(.levels_step, code[k], fixed = TRUE)
    call <- .levels_call(levels, .def_narrowing(code, k, levels))
    code[k] <- paste0(substr(code[k], 1L, at - 1L), call,
                      substring(code[k], at + attr(at, "match.length")),
                      if (length(gone)) paste0(" |>\n  ", .lay(.cl("drop_study_levels", as.list(q(gone))), lead = 2L)))
  }
  code
}

# An analysis's `post` steps.  complete_hierarchy() is written in full:
# `variables =` the row's, `under =` from its report's code lists (the
# values and their parents as they are in the ARD: the codes),
# whichever of them the step does not give itself.
.post_steps <- function(x, r) {
  steps <- as.list(.split_post(r$post))
  un <- attr(x, "under")[[r$output_id]]
  lapply(steps, function(s) {
    e <- tryCatch(str2lang(s), error = function(err) NULL)
    if (!is.call(e) || !identical(e[[1L]], quote(complete_hierarchy))) return(s)
    given <- as.list(e)[-1L]
    vars <- .split_bar(r$variables)
    args <- lapply(given, function(g) paste(deparse(g, width.cutoff = 500L), collapse = " "))
    nm_given <- names(given) %||% rep("", length(given))
    # (the first argument without a name is `variables`)
    if (!"variables" %in% nm_given && !(length(given) && !nzchar(nm_given[1L]))) {
      args <- c(list(variables = .c_str(vars)), args)
    }
    if (!"under" %in% names(given)) {
      pairs <- list()
      for (k in seq_along(vars)[-1L]) {
        u <- un[[vars[k]]]
        if (!length(u)) next
        # (the codes, as the data holds them)
        child <- names(u)
        nm <- ifelse(make.names(child) == child, child, q(child))
        pairs[[vars[k]]] <- .cl("c", as.list(paste(nm, "=", q(unname(u)))))
      }
      if (length(pairs)) args$under <- .cl("list", pairs)
    }
    .cl("complete_hierarchy", args)
  })
}

# A step that puts the ARD of an analysis that is not cards' in its code
# lists' order (relevel_ard()): cardx's survfit makes the arms' factor
# again, alphabetical.  The code lists' columns the analysis reads; none
# for cards' own, which keep the data's order.
.relevel_step <- function(x, r) {
  if (.ard_keeps_order(r)) return(list())
  lv <- attr(x, "levels")[[r$output_id]]
  read <- .ard_read_vars(r)
  v <- intersect(names(lv), read)
  # (a variable its data row gives its levels: as that data has them)
  ad <- .adata_sheet(x)
  if (nrow(ad)) ad <- .adata_of(ad, r$output_id)
  from <- .item_cell(r, "from")
  d <- if (!is.na(from)) from else .data_col(r)[1L]
  own <- if (!is.na(d) && d %in% ad$data_id) {
    ch <- .adata_chain(ad, d)
    intersect(.levels_vars(ad$levels[match(ch, ad$data_id)]), read)
  }
  if (!length(v) && !length(own)) return(list())
  list(.cl("relevel_ard", c(stats::setNames(as.list(.cl_name(v)), v),
                            stats::setNames(as.list(sprintf("levels(%s$%s)", d, own)), own))))
}

# What the analyses `rd` (a report's) read of each of its analysis data
# `ids`, for .adata_lines(): `reads`, the columns (by, strata, variables; a
# denominator's by) a data that keeps columns keeps; `needs`, the
# subject-level columns it takes from its subjects' data: the groups its
# analyses' denominators count by; `dens`, the denominators.  One reader for
# the ARD program and for the data part of a report with objects of its own
# (SR1203: the same data in both)
.adata_uses <- function(ids, rd, keys, levels = NULL) {
  dcol <- .data_col(rd)
  # (the categories the program orders when it reads the data, and the ones
  # with a code list, are not ordered again)
  done <- c(.ard_category_vars(rd, levels), names(levels))
  list(
    order = lapply(stats::setNames(ids, ids), function(d) {
      on <- !is.na(dcol) & dcol == d
      den <- !is.na(rd$denominator) & rd$denominator == d
      v <- unique(c(unlist(lapply(which(on), function(i) .row_order_vars(rd[i, ]))),
                    unlist(lapply(rd$by[den], .split_bar))))
      setdiff(v, done)
    }),
    reads = lapply(stats::setNames(ids, ids), function(d) {
      on <- !is.na(dcol) & dcol == d
      den <- !is.na(rd$denominator) & rd$denominator == d
      # (a template item: not the columns it makes, but the ones its calls,
      # conditions and derive read; an item whose condition rows run on d,
      # SR0944, the columns those rows read)
      by_rows <- vapply(seq_len(nrow(rd)), function(k) d %in% .item_cond_data(rd[k, ]), NA)
      own <- lapply(which(on | by_rows), function(i) .item_reads(rd[i, ], d))
      made <- unlist(lapply(own, attr, "made"))
      unique(c(setdiff(unlist(lapply(c(rd$by[on], rd$strata[on], rd$variables[on]), .split_bar)), made),
               unlist(own),
               unlist(lapply(rd$by[den], .split_bar))))
    }),
    needs = lapply(stats::setNames(ids, ids), function(d) {
      on <- which(!is.na(dcol) & dcol == d)
      unique(unlist(lapply(on, function(i) .den_needs(rd[i, ], keys))))
    }),
    groups = unique(unlist(lapply(rd$by, .split_bar))),
    dens = rd$denominator)
}

# The columns an analysis shows as columns or pages: its by and strata, and
# those of the calls of a template item (the order of a category's values is
# set on these, tflspec#1462; the categories of a categorical analysis are put in
# their order when the data are read, .ard_category_vars())
.row_order_vars <- function(r) {
  own <- unlist(lapply(c(r$by, r$strata), .split_bar))
  ar <- tryCatch(.item_ards(r), error = function(e) NULL)
  calls <- unlist(lapply(ar, function(e)
    unlist(lapply(e[intersect(c("by", "strata"), names(e))], .split_bar))))
  v <- unique(as.character(c(own, calls)))
  v[!is.na(v) & nzchar(v) & !grepl("^(TRT|ARM|ACTARM)", v)]
}

# the steps of a derive and of the code lists: dplyr::mutate(...),
# set_levels().  With code lists, a data made from another is made factors
# again: the columns it derives, and the values its rows no longer have that
# the lists do not list (a population's: not the screen failures' arm)
.derive_steps <- function(derive, levels = NULL) {
  d <- .split_bar(derive)
  c(if (length(d)) sprintf("dplyr::mutate(%s)", paste(d, collapse = ", ")),
    if (length(levels)) .levels_step)
}

# `nm <- src |> dplyr::filter(cond)`: a data made for an analysis (with code
# lists made factors again, as .derive_steps())
.made_line <- function(nm, src, cond, levels = NULL) {
  .make_code(nm, src, c(sprintf("dplyr::filter(%s)", cond),
                        if (length(levels)) .levels_step))
}

# The categories a program puts in their order (order_levels()): the
# variables of its categorical analyses, those with no code list (the arms
# are found by their names).  One the data has no numeric pair of (SEXN)
# is left as it is: the ARD sorts it, as it always did.
.ard_category_vars <- function(a, levels = NULL) {
  if (is.null(a$method) || is.null(a$variables)) return(character())
  keys <- tfl_ard_methods()
  kind <- vapply(a$method, function(m) {
    k <- .method_key(m, keys)
    if (is.na(k)) "" else keys$kind[k]
  }, "")
  v <- unique(unlist(lapply(a$variables[kind == "categorical"], .split_bar)))
  # (not the arms: order_levels() finds them by their names)
  setdiff(v[!grepl("^(TRT|ARM|ACTARM)", v)], names(levels))
}

# order_levels() as a step of a read: the categories named when there are
.order_levels_step <- function(cats, from = NULL, one_to_one = FALSE, back_to_text = FALSE) {
  args <- c(if (length(cats)) .lay(.c_str(cats), width = Inf),
            if (length(from)) paste("from =", from),
            if (one_to_one) "one_to_one = TRUE",
            if (back_to_text) "back_to_text = TRUE")
  sprintf("order_levels(%s)", paste(args, collapse = ", "))
}

# A program's own read of a dataset (no study setup file): the blanks as
# NA, as study$adam has them (blank_as_na(), a study helper)
.blank_read_step <- "blank_as_na()"

# The datasets and populations analyses `a` (and analysis data `nad`)
# read: their lines, with set_levels() when there are code lists
.ard_data_lines <- function(x, a, nad, levels = NULL) {
  pops <- unique(stats::na.omit(c(a$population_id,
                                  a$denominator[a$denominator %in%
                                                  x$populations$population_id],
                                  nad$population_id)))
  den_ds <- a$denominator[a$denominator %in% x$datasets$dataset &
                            !a$denominator %in% .den_words]
  used_ds <- unique(stats::na.omit(c(a$dataset, den_ds,
                                     nad$from[nad$from %in% x$datasets$dataset],
                                     x$populations$dataset[
    x$populations$population_id %in% pops])))
  # the arms and the categories in their numeric order when the data has it
  # (TRT01A by TRT01AN, ARM by ARMN, SEX by SEXN, RACE by RACEN:
  # order_levels(), a study helper), as every dataset is read -- a model's
  # reference arm, a comparison's pairs, a table's columns -- before the code
  # lists, whose order wins
  code <- character()
  cats <- .ard_category_vars(a, levels)
  # (ADSL first: the other datasets' arms are ordered by its)
  has_adsl <- .subject_data() %in% toupper(used_ds)
  used_ds <- used_ds[order(toupper(used_ds) != .subject_data())]
  for (ds in used_ds) {
    r <- x$datasets[x$datasets$dataset == ds, ]
    obj <- .r_name(ds)
    d <- .split_bar(r$derive[1L])
    # (no code lists here: they go on each analysis set and each analysis
    # data, after its filter)
    steps <- c(.order_levels_step(cats, if (has_adsl && toupper(ds) != .subject_data()) .r_name(.subject_data())))
    if (isTRUE(.ctx("study_setup"))) {
      # the study's setup file has read it, with its derive: the object is
      # study$adam's (blanks NA, the study's code lists' levels: a column
      # with one is a factor already, which order_levels() leaves as it is,
      # and the report's code lists are set again after each filter); the
      # object's own steps, and no line when none is left
      if (length(steps)) code <- c(code, .make_code(obj, obj, steps))
      next
    }
    # (the program's own read is study$adam's: the derive, then the blanks
    # as NA, then the levels of the code lists adam_meta maps in it)
    code <- c(code, .make_code(obj, .reader(r$path[1L]), c(
      if (length(d)) sprintf("dplyr::mutate(%s)", paste(d, collapse = ", ")),
      .blank_read_step, .adam_meta_read_step(x$adam_meta, ds), steps)))
  }
  pop_code <- character()
  for (pid in pops) {
    r <- x$populations[x$populations$population_id == pid, ]
    obj <- paste0("pop_", .r_name(pid))
    src <- .r_name(r$dataset[1L])
    pop_code <- c(pop_code, .make_code(obj, src, c(
      if (!is.na(r$where[1L])) sprintf("dplyr::filter(%s)", r$where[1L]),
      # the code lists after its filter and its derive, always: the factors
      # are made of the records the set keeps
      .derive_steps(r$derive[1L], levels))))
  }
  list(data = code, pops = pop_code, used_ds = used_ds, pops_id = pops)
}

# A report's data part: the datasets, the analysis sets and the analysis
# data it reads -- `data` (data_ids of its analysis data, with those they
# are made from; NULL: all its own), and the analysis set and dataset a
# listing reads besides -- the part a figure's or a listing's program
# starts with, its own steps reading them by name
.ard_data_part <- function(x, o, data = NULL, population_id = NULL,
                           dataset = NULL, levels = NULL, items = NULL,
                           objects = NULL) {
  subj <- .subject_key(x)
  ad_o <- .adata_of(.adata_sheet(x), o)
  # the report's own objects (its value and model items), after its data
  ob <- .ard_objects_part(x, o, items, ad_o, levels, objects)
  if (is.null(objects) && !is.null(data)) data <- union(data, ob$data)
  miss <- setdiff(data, ad_o$data_id)
  if (length(miss)) {
    .ard_stop(sprintf("%s reads analysis data %s, which its ard.analysis_data does not define.",
                      o, paste(miss, collapse = ", ")))
  }
  ids <- if (is.null(data)) ad_o$data_id else
    .adata_used(ad_o, data.frame(data = data, stringsAsFactors = FALSE))
  nad <- ad_o[ad_o$data_id %in% ids, , drop = FALSE]
  a <- data.frame(population_id = population_id %||% NA_character_,
                  dataset = dataset %||% NA_character_,
                  denominator = NA_character_, stringsAsFactors = FALSE)
  if (length(ob$lines)) a <- rbind(a, ob$reads)
  dl <- .ard_data_lines(x, a, nad, levels)
  xo <- x
  xo$analysis_data <- ad_o
  # (a report with objects of its own: its data with the columns its analyses
  # read, as its ARD program makes them, SR1203)
  use <- if (length(ob$report)) .adata_uses(ids, ob$report$items, tfl_ard_methods(), levels)
  made <- .adata_lines(xo, ids, subj, levels, reads = use$reads %||% list(),
                       order = use$order %||% list(),
                       needs = use$needs %||% list(), dens = use$dens %||% character(),
                       groups = use$groups)
  # the named values (the study's, the report's) its objects read by name
  vals <- .data_part_values(x, o, c(dl$pops, made, ob$lines), length(ob$lines) > 0L)
  # one section, `# ---- data ----`: the datasets as the setup (or the
  # program's own reads) made them, the analysis set, the analysis data.  The
  # analysis set is the object <dataset>_sub (.ard_sub_names()), so a code
  # step's `adsl_sub` is in reach in the program, the preview and the build
  # check alike
  setup <- isTRUE(.ctx("study_setup"))
  head <- c(if (!setup) .adam_meta_block(x$adam_meta, dl$used_ds),
            if (length(dl$data) && !setup) c("# ---- input data ----", dl$data, ""),
            if (length(vals)) c("# ---- objects ----", vals, ""),
            "# ---- data ----", if (setup) dl$data)
  code <- c(head,
            if (length(dl$pops)) c(if (length(head) > 1L) "", dl$pops),
            if (length(made)) c(if (length(dl$pops) || length(head) > 1L) "", made),
            if (length(ob$lines)) c("", ob$lines))
  code <- .pop_identity(.pop_as_adata(code, ids))
  # (the code lists' step, with each data's lists as its filter leaves them)
  code <- .levels_put(c(if (length(levels)) .codelists_block(
      levels, "# ---- code lists: each value in its order ----"), code), levels)
  code <- .adam_narrow_put(code, x$adam_meta, c(names(levels), .levels_vars(ad_o$levels)))
  # (a data row's name is the row's, whether this part makes it or a session
  # made it before)
  .data_tidy(.ard_sub_names(code, x, ob$datasets, ob$notes, if (length(ob$lines)) ad_o$data_id))
}

# The lines of the named values (`analysis: objects:`) a data part with
# objects of its own reads: all of the study's and the report's, as its ARD
# program has them, when one is read by name; none else
.data_part_values <- function(x, o, code, objects) {
  ob <- .objects_sheet(x)
  if (!objects || !nrow(ob)) return(character())
  ob <- ob[is.na(ob$output_id) | ob$output_id == o, , drop = FALSE]
  read <- tryCatch(all.names(parse(text = code, keep.source = FALSE)), error = function(e) character())
  if (!any(ob$object_id %in% read)) return(character())
  .objects_lines(ob[order(!is.na(ob$output_id)), , drop = FALSE])
}

# A report's own objects: its `type: value` and `type: model` items
# (`items`: its analysis rows), made by its program after its data rows and
# before its content, in the order written (SR1202), each by the ARD
# program's own writer (.ard_item_made()).  An item that reads an item that
# makes an ARD (by `from:` or by its name in the code) is a step of the ARD's
# making, not an object of the report: left out, with what reads it.
# `only`: the names of the ones to make (a session's: a data already there
# is read by its name, not made again); NULL: all.
# list(report = <the report's items, when it has such an item>,
# lines, names, data = <the data rows they read>, reads = <the datasets and
# the analysis sets they read by themselves>, datasets, notes = <the data
# made for one>: .ard_sub_names())
.ard_objects_part <- function(x, o, items, ad_o = .adata_of(.adata_sheet(x), o), levels = NULL,
                              only = NULL) {
  none <- list(lines = character(), names = character(), data = character(), reads = NULL,
               datasets = character(), notes = character())
  if (is.null(items) || !nrow(items)) return(none)
  a <- items[items$output_id %in% o, , drop = FALSE]
  want <- .ard_object_items(a)
  if (!length(want)) return(none)
  a <- .item_bign(.item_param_where(.item_attach(x, a)))
  subj <- .subject_key(x)
  keys <- tfl_ard_methods()
  xo <- x
  xo$analysis_data <- ad_o
  dcol <- .data_col(a)
  from <- .item_froms_given(a)
  own <- !is.na(dcol)
  for (i in which(own)) a$population_id[i] <- .adata_pop(ad_o, dcol[i])
  # the records of one dataset, analysis set and condition: the subjects'
  # columns the analyses that read them need, as in the ARD program
  grp <- paste(a$dataset, a$population_id, a$where, sep = "\r")
  take <- function(i) {
    k <- which(!own & grp == grp[i])
    tk <- unique(unlist(lapply(k, function(j) .den_needs(a[j, ], keys))))
    setdiff(tk, c(subj, .derive_names(x$populations$derive[
      x$populations$population_id %in% a$population_id[i]])))
  }
  # the names the ARD program gives its items, taken here too: one name in both
  top <- which(is.na(a$parent %||% rep(NA_character_, nrow(a))))
  sheet <- .objects_sheet(x)
  taken <- c(.r_name(x$datasets$dataset), paste0("pop_", .r_name(x$populations$population_id)),
             ad_o$data_id, sheet$object_id)
  ard_names <- .ard_item_names(a$analysis_id[top], c(taken, .ard_fun_names()),
                               given = .item_names_given(a)[top])
  avoid <- c(taken, ard_names, "ard", "ards", "report_id",
             if (length(levels)) .cl_name(names(levels)), .ard_helper_names)
  out <- none
  out$report <- list(items = a)
  reads <- list()
  for (i in want) {
    r <- a[i, ]
    .ard_from_check(a[i, , drop = FALSE])
    pre <- character()
    dname <- if (!is.na(from[i])) from[i] else if (own[i]) dcol[i] else "NULL"
    pid <- r$population_id
    ds <- r$dataset
    whr <- if (!is.na(r$where)) r$where
    note <- NULL
    if (is.na(from[i]) && !own[i] && !(is.na(pid) && is.na(ds))) {
      # no data row: its dataset's records of the analysis set's subjects
      pop <- if (!is.na(pid)) paste0("pop_", .r_name(pid))
      pop_ds <- if (!is.na(pid)) x$populations$dataset[match(pid, x$populations$population_id)]
      is_pop <- !is.null(pop) && (is.na(ds) || identical(ds, pop_ds))
      dname <- if (is_pop) pop else .r_name(ds)
      join <- if (!is.null(pop) && !is_pop) {
        .subjects_join(pop, subj, utils::head(take(i), 1L), utils::tail(take(i), -1L))
      }
      steps <- c(join, if (!is.null(whr)) sprintf("dplyr::filter(%s)", whr),
                 if (length(levels) && !is_pop) .levels_step)
      ds <- if (is.na(ds)) pop_ds else ds
      note <- paste0("the records. ", ds, if (!is.null(join)) sprintf(" of the subjects of %s", pop))
    } else {
      steps <- if (is.na(from[i]) && !is.null(whr)) {
        c(sprintf("dplyr::filter(%s)", whr), if (length(levels)) .levels_step)
      }
      ds <- if (own[i]) .adata_dataset(ad_o, dcol[i]) %||% dcol[i]
      note <- sprintf("made from %s.", dname)
    }
    if (length(steps)) {
      nm <- make.unique(c(avoid, paste0(dname, "_", .r_name(r$analysis_id))), sep = "_")[length(avoid) + 1L]
      avoid <- c(avoid, nm)
      pre <- .make_code(nm, dname, steps)
      out$datasets[[nm]] <- ds
      out$notes[[nm]] <- note
      dname <- nm
    }
    it <- .ard_item_made(xo, a, i, dname, ard_names[match(i, top)], avoid, keys, subj)
    avoid <- it$avoid
    if (!is.null(only) && !it$name %in% only) next
    out$lines <- c(out$lines, if (length(out$lines)) "", pre, it$lines)
    out$names <- c(out$names, it$name)
    out$data <- c(out$data, if (is.na(from[i]) && own[i]) dcol[i] else if (from[i] %in% ad_o$data_id) from[i],
                  intersect(.item_code_names(r), ad_o$data_id))
    # (the analysis set: the one it is of, when it reads it)
    if ((is.na(from[i]) && !own[i]) || (!is.na(pid) && "population" %in% .item_code_names(r))) {
      reads[[length(reads) + 1L]] <- data.frame(
        population_id = pid, dataset = if (own[i] || !is.na(from[i])) NA_character_ else r$dataset,
        denominator = NA_character_, stringsAsFactors = FALSE)
    }
  }
  out$data <- unique(out$data)
  out$reads <- do.call(rbind, reads)
  out
}

# The names an item's R reads: its `code` and its `args`
.item_code_names <- function(r) {
  x <- .item_code_texts(r)
  # (arguments as they are written in a call)
  unique(unlist(lapply(x, function(e) {
    p <- tryCatch(parse(text = e, keep.source = FALSE), error = function(err) NULL)
    if (is.null(p)) p <- tryCatch(parse(text = sprintf("f(%s)", e), keep.source = FALSE),
                                  error = function(err) NULL)
    all.names(p)
  })))
}

.item_code_texts <- function(r) {
  x <- c(.item_cell(r, "code"), .item_cell(r, "args"))
  x[!is.na(x)]
}

# The rows of a report's items `a` that are objects of the report: its top
# value and model items, without those made from an item that makes an ARD
.ard_object_items <- function(a) {
  if (!nrow(a)) return(integer())
  top <- is.na(a$parent %||% rep(NA_character_, nrow(a)))
  type <- vapply(seq_len(nrow(a)), function(i) .item_type(a[i, ]), "")
  given <- .item_names_given(a)
  nm <- ifelse(is.na(given), ifelse(type == "ard", .ard_item_names(a$analysis_id),
                                    vapply(a$analysis_id, .ard_model_name, "")), given)
  # (an ARD by its name as a value: not a column `data$counts`, not a
  # function's name; a value may be a function)
  ards <- nm[top & type == "ard"]
  gone <- character()
  out <- integer()
  for (i in which(top & type != "ard")) {
    r <- a[i, ]
    from <- .item_cell(r, "from")
    ex <- .item_code_texts(r)
    syms <- unlist(lapply(ex, .expr_cols))
    if (!length(syms)) syms <- unlist(lapply(sprintf("f(%s)", ex), .expr_cols))
    if (any(c(from, syms) %in% c(ards, gone)) || any(.item_code_names(r) %in% gone)) {
      gone <- c(gone, nm[i])
    } else {
      out <- c(out, i)
    }
  }
  out
}

# Which of a figure's top items `top` (rows of `a`, their own names `given`,
# NA none) its ARD program makes: those that make an ARD, the steps made from
# one, and the figure's objects (.ard_object_items()) one of them reads,
# itself or through another (its name in a cell of the item or of one of its
# sub-items, `rows` all of the report's); every one when none makes an ARD
# (.no_report_ard_stop() says it)
.ard_items_needed <- function(a, rows, top, given) {
  nm <- ifelse(is.na(given), vapply(a$analysis_id[top], .ard_model_name, ""), given)
  if (!any(vapply(top, function(i) .item_type(a[i, ]) == "ard", NA))) return(rep(TRUE, length(top)))
  need <- !top %in% rows[.ard_object_items(a[rows, , drop = FALSE])]
  parent <- a$parent %||% rep(NA_character_, nrow(a))
  cells <- vapply(top, function(i) {
    of <- a$analysis_id[i]
    repeat {
      more <- setdiff(a$analysis_id[rows[parent[rows] %in% of]], of)
      if (!length(more)) break
      of <- c(of, more)
    }
    r <- a[rows[a$analysis_id[rows] %in% of], setdiff(names(a), c("analysis_id", "label")), drop = FALSE]
    x <- unlist(lapply(r, as.character), use.names = FALSE)
    paste(x[!is.na(x)], collapse = "\n")
  }, "")
  word <- paste0("(?<![\\w.])\\Q", nm, "\\E(?![\\w.])")
  repeat {
    read <- vapply(word, function(w) any(grepl(w, cells[need], perl = TRUE)), NA, USE.NAMES = FALSE)
    if (!any(read & !need)) return(need)
    need <- need | read
  }
}

# The names of a report's objects (.ard_object_items()) as its program gives them
.ard_object_names <- function(x, output_id) {
  a <- x$analyses
  if (is.null(a) || !nrow(a)) return(character())
  as.character(.ard_objects_part(x, output_id, a)$names)
}

# A program's data section without a blank line after its heading or two
# blank lines in a row (what a part left empty leaves)
.data_tidy <- function(code) {
  blank <- !nzchar(code)
  drop <- which(blank & c(FALSE, blank[-length(blank)]))
  after <- which(code == "# ---- data ----") + 1L
  after <- after[after <= length(code) & blank[pmin(after, length(code))]]
  drop <- unique(c(drop, after))
  if (!length(drop)) return(code)
  structure(code[-drop], renamed = attr(code, "renamed"))
}

# ---- the program ---------------------------------------------------------

# The analyses `a`: their data, their analysis sets, one statement each
# (`.ard_<id> <- call |> format |> tag_ard()`), bound into `ard`, the
# report's ARD: only the object named `ard` joins the study ARD (canon
# 11-29).  `levels`: each report's code lists (.codelist_levels_by()).  One
# report's program starts with `output_id <- "..."`; the study's has a part a
# report, each report's `ard` into `ards`.
# `save`: one report's `ard` then saved (save_ard()): its arguments after
# output_id (`args`, a named list of R), and a comment above.
.ard_body_lines <- function(x, a, levels = NULL, save = NULL) {
  subj <- .subject_key(x)
  # (an item's condition rows and calls, from their sheets; an item's
  # `where` that is one of its params: each condition's own)
  a <- .item_bign(.item_param_where(.item_attach(x, a)))
  # an analysis on an analysis data is of its population: the data is its
  # own report's (analysis_data is by report); the named data each report
  # reads (and its denominator), with the rows they are made from
  ad <- .adata_sheet(x)
  x$analysis_data <- ad
  dcol <- .data_col(a)
  outs <- unique(a$output_id)
  for (i in which(!is.na(dcol))) {
    a$population_id[i] <- .adata_pop(.adata_of(ad, a$output_id[i]), dcol[i])
  }
  named <- lapply(stats::setNames(outs, outs), function(o) {
    ad_o <- .adata_of(ad, o)
    .adata_used(ad_o, a[a$output_id == o, , drop = FALSE])
  })
  nad_of <- function(o) {
    ad_o <- .adata_of(ad, o)
    ad_o[ad_o$data_id %in% named[[o]], , drop = FALSE]
  }
  nad <- do.call(rbind, c(list(ad[0L, , drop = FALSE]), lapply(outs, nad_of)))
  several <- length(outs) > 1L
  # the study's program with code lists: each report's part reads its data
  # with its own (a report's factors are not the next report's)
  own_data <- several && length(levels) > 0L
  lv_of <- function(o) if (is.null(levels)) NULL else levels[[o]]
  lv1 <- if (!several) lv_of(outs[1L])
  # the named values: the study's, then each report's (in its part)
  ob_all <- .objects_sheet(x)
  ob_study <- .objects_lines(ob_all[is.na(ob_all$output_id), , drop = FALSE])
  ob_report <- function(o) {
    .objects_lines(ob_all[!is.na(ob_all$output_id) & ob_all$output_id == o, , drop = FALSE])
  }
  code <- if (!several) c(sprintf("report_id <- %s", q(outs[1L])), "")
  if (own_data) {
    used_ds <- character()
    pops <- character()
    # (each report's part reads its data: the ADaM metadata its reads use, once)
    if (!isTRUE(.ctx("study_setup"))) {
      code <- c(code, .adam_meta_block(x$adam_meta, .ard_data_lines(x, a, nad, NULL)$used_ds))
    }
  } else {
    dl <- .ard_data_lines(x, a, nad, lv1)
    used_ds <- dl$used_ds
    pops <- dl$pops_id
    # one data section (`# ---- data ----`): the datasets as the setup file
    # (or the program's own reads) made them, the analysis set, the analysis
    # data; the program's own reads, and the named values, come before it
    setup <- isTRUE(.ctx("study_setup"))
    ob1 <- c(ob_study, if (!several) ob_report(outs[1L]))
    code <- c(code,
              if (!setup) .adam_meta_block(x$adam_meta, used_ds),
              if (length(lv1)) .codelists_block(
                lv1, "# ---- code lists: each value in its order, as it is in the ARD ----",
                "# (a value a list does not have stops the program: add it to the list)"),
              if (length(dl$data) && !setup) c("# ---- input data ----", dl$data, ""),
              if (length(ob1)) c("# ---- objects ----", ob1, ""),
              if (!several || (setup && length(dl$data))) "# ---- data ----",
              if (setup) dl$data,
              if (length(dl$pops) && !several) c(if (setup && length(dl$data)) "", dl$pops))
  }
  keys <- tfl_ard_methods()
  par <- a$parent %||% rep(NA_character_, nrow(a))
  if (several) code <- c(code, if (length(code)) "", "ards <- list()")
  # each analysis's data, by the name the program gives it (tfl_ard_data_names())
  dnames <- list()
  one_ds <- character()
  one_note <- character()
  one_dn <- data.frame(output_id = character(), analysis_id = character(),
                       data = character(), stringsAsFactors = FALSE)
  for (o in outs) {
    xo <- x
    ad_o <- .adata_of(ad, o)
    xo$analysis_data <- ad_o
    rows <- which(a$output_id == o)
    lv <- if (several) lv_of(o) else lv1
    part <- NULL
    if (own_data) {
      dl <- .ard_data_lines(x, a[rows, , drop = FALSE], nad_of(o), lv)
      used_ds <- dl$used_ds
      pops <- dl$pops_id
      part <- c(if (length(lv)) .codelists_lines(lv), dl$data, dl$pops, ob_study)
    } else if (several) {
      # (its own analysis sets: a name means one thing in a report's part)
      dl_o <- .ard_data_lines(x, a[rows, , drop = FALSE], nad_of(o), NULL)
      pops <- dl_o$pops_id
      part <- dl_o$pops
    }
    if (several) part <- c(part, ob_report(o))
    # the data the program makes itself, each with its dataset and what it
    # is (the comment above it once named <dataset>_sub)
    auto_ds <- character()
    auto_note <- character()
    # each analysis's data: the dataset, restricted to the population's
    # subjects (or the population itself when it is that dataset), and to
    # the analysis's own subset -- made once, under a name, for every
    # analysis that reads it
    taken <- c(.r_name(used_ds), paste0("pop_", .r_name(pops)), ad_o$data_id,
               ob_all$object_id)
    data_of <- character()
    rd <- a[rows, , drop = FALSE]
    use <- .adata_uses(named[[o]], rd, keys, lv)
    made <- .adata_lines(xo, named[[o]], subj, lv, reads = use$reads, order = use$order,
                         needs = use$needs, dens = use$dens, groups = use$groups)
    # the analyses reading the same records (dataset, analysis set, where)
    # share one data: it takes the union of the ADSL columns they need
    grp <- paste(a$dataset[rows], a$population_id[rows], a$where[rows], sep = "\r")
    own <- is.na(dcol[rows])
    take_of <- lapply(split(seq_along(rows)[own], grp[own]), function(k)
      unique(unlist(lapply(rows[k], function(i) .den_needs(a[i, ], keys)))))
    # the items' own names (`name:`) and inputs (`from:`)
    given_nm <- .item_names_given(a)
    from_of <- .item_froms_given(a)
    for (i in rows) .ard_from_check(a[i, , drop = FALSE])
    data_name <- vapply(rows, function(i) {
      r <- a[i, ]
      # an item with `from:` reads that object (the pipe), no data of its own
      if (!is.na(from_of[i])) return(from_of[[i]])
      # on an analysis data: it, or its records the analysis's condition keeps
      if (!is.na(dcol[i])) {
        if (is.na(r$where)) return(dcol[i])
        key <- paste(dcol[i], r$where, sep = "\r")
        if (!is.na(data_of[key])) return(data_of[[key]])
        nm <- make.unique(c(taken, dcol[i]), sep = "_")[length(taken) + 1L]
        taken <<- c(taken, nm)
        data_of[[key]] <<- nm
        auto_ds[[nm]] <<- .adata_dataset(ad_o, dcol[i]) %||% dcol[i]
        # (its condition is the filter line below: no "where" of its own, which
        # ended the comment with nothing after it, as the analysis data's)
        auto_note[[nm]] <<- sprintf("made from %s.", dcol[i])
        made <<- c(made, .made_line(nm, dcol[i], r$where, lv))
        return(nm)
      }
      pid <- r$population_id
      pop <- if (!is.na(pid)) paste0("pop_", .r_name(pid))
      ds <- if (!is.na(r$dataset)) .r_name(r$dataset) else pop
      pop_ds <- if (!is.na(pid)) x$populations$dataset[
        x$populations$population_id == pid][1L]
      # the population's subjects (the records joined to them), then the
      # analysis's own condition (filter() drops the rows it leaves NA)
      whr <- if (!is.na(r$where)) r$where
      join <- NULL
      if (is.null(pop) || identical(r$dataset, pop_ds) || is.na(r$dataset)) {
        src <- if (is.null(pop)) ds else pop
      } else {
        src <- ds
        # (not a column the population's derive makes: the record's own)
        g <- grp[match(i, rows)]
        tk <- setdiff(take_of[[g]], .derive_names(
          x$populations$derive[x$populations$population_id %in% pid]))
        # (the first, the arm, is the subjects'; the rest may be the records' own)
        join <- .subjects_join(pop, subj, utils::head(setdiff(tk, subj), 1L), utils::tail(setdiff(tk, subj), -1L))
      }
      # no dataset and no population: no data (as before, `data` is NULL)
      if (is.null(src)) return("NULL")
      # (a population, or a dataset read as it is; with code lists, a dataset
      # has none yet: it is made again under a name of its own, with them)
      if (is.null(whr) && is.null(join) && src %in% taken &&
          !(is.null(pop) && length(lv))) return(src)
      key <- paste(c(src, pop, whr), collapse = "\r")
      if (!is.na(data_of[key])) return(data_of[[key]])
      base <- paste(c(if (!is.na(r$dataset)) .r_name(r$dataset) else
        .r_name(pop_ds), if (!is.na(pid)) .r_name(pid)), collapse = "_")
      nm <- make.unique(c(taken, base), sep = "_")[length(taken) + 1L]
      taken <<- c(taken, nm)
      data_of[[key]] <<- nm
      auto_ds[[nm]] <<- if (!is.na(r$dataset)) r$dataset else pop_ds
      rid <- r$records %||% NA
      rk <- if (!is.na(rid)) match(rid, .records_sheet(x)$record_id) else NA
      take_txt <- unique(setdiff(take_of[[grp[match(i, rows)]]] %||% character(), subj))
      auto_note[[nm]] <<- paste0(
        "the records. ",
        if (!is.na(rk)) paste0(rid, if (!is.na(.records_sheet(x)$label[rk]))
          paste0(" \u2014 ", .records_sheet(x)$label[rk])) else
          if (!is.na(r$dataset)) r$dataset else pop_ds,
        if (!is.null(join)) sprintf(" of the subjects of %s", pop),
        if (!is.null(join) && length(take_txt)) sprintf(", %s from ADSL", paste(take_txt, collapse = ", ")))
      # (no "; where": its condition is the filter line below)
      made <<- c(made, .make_code(nm, src, c(
        join, if (!is.null(whr)) sprintf("dplyr::filter(%s)", whr),
        if (length(lv)) .levels_step)))
      nm
    }, "")
    names(data_name) <- as.character(rows)
    # (an item's `from:` is an object, not data the program makes: no data
    # of its own, as an item with no dataset)
    dn <- data.frame(output_id = o, analysis_id = a$analysis_id[rows],
                     data = ifelse(is.na(from_of[rows]), unname(data_name), "NULL"),
                     stringsAsFactors = FALSE)
    if (several) {
      # the report's part, its code lists put on what its analyses read
      # once the analyses are written (below), as in one report's program
      seg_from <- length(code) + 1L
      code <- c(code, "", sprintf("# ---- %s ----", o),
                sprintf("report_id <- %s", q(o)), part, made)
      seg_an <- length(code) + 1L
    } else if (length(made)) {
      code <- c(code, if (length(code) && nzchar(code[length(code)]) &&
                          code[length(code)] != "# ---- data ----") "", made)
    }
    if (!several) code <- c(code, "", "# ---- analyses ----")
    # each analysis's ARD under a name of its own: .ard_<id>
    top <- rows[is.na(par[rows])]
    fun_names <- .ard_fun_names()
    ard_names <- .ard_item_names(a$analysis_id[top], c(taken, fun_names), given = given_nm[top])
    avoid <- c(taken, ard_names, paste0(ard_names, "_conditions"), paste0(ard_names, "_one"),
               "ard", "ards", "report_id", if (length(lv)) .cl_name(names(lv)),
               .ard_helper_names)
    # (a figure's value or model no item that makes an ARD reads is the
    # figure's own, made by its program: not made here, SR1203)
    need <- if (o %in% x$figures) .ard_items_needed(a, rows, top, given_nm[top]) else
      rep(TRUE, length(top))
    for (j in which(need)) {
      i <- top[j]
      it <- .ard_item_made(xo, a, i, data_name[[as.character(i)]], ard_names[j], avoid, keys, subj)
      avoid <- it$avoid
      code <- c(code, if (j > which(need)[1L] || several) "", it$lines)
    }
    # the report's ARD is the object named `ard` (canon 11-29), the one
    # thing that joins the study ARD: the items that make an ARD bound into
    # it (one: its ARD as it is; a model or a value makes none)
    is_ard <- vapply(top, function(i) .item_type(a[i, ]) == "ard", TRUE)
    bind <- ard_names[is_ard]
    if (!length(bind)) .no_report_ard_stop(o, a$analysis_id[top])
    bound <- if (length(bind) == 1L) bind else
      .cl("bind_items", as.list(bind))
    if (several) {
      seg <- seq.int(seg_from, length(code))
      renamed <- .ard_sub_names(.levels_where_read(code[seg], lv, first_an = seg_an - seg_from + 1L,
                                                    meta = x$adam_meta,
                                                    own = .levels_vars(.adata_of(.adata_sheet(x), o)$levels)),
                                x, auto_ds, auto_note)
      dnames[[o]] <- .data_names_renamed(dn, attr(renamed, "renamed"), x)
      code <- c(code[seq_len(seg_from - 1L)], renamed)
    } else {
      one_ds <- auto_ds
      one_note <- auto_note
      one_dn <- dn
    }
    # (an item named `ard` is it already)
    last <- c(if (!identical(bound, "ard")) .pipe_code("ard", bound), if (several) {
      "ards[[report_id]] <- ard"
    } else if (length(save)) {
      # the report's ARD into the study's
      c(if (!is.null(save$comment)) save$comment,
        .lay(.cl("save_ard", c(list("ard", "report_id"), save$args))))
    })
    if (length(last)) code <- c(code, "", last)
  }
  # bind_items(), not cards::bind_ard(): bind_ard() does not count output_id
  # / analysis_id as part of a row's key, so the same statistic in two
  # outputs (AGE's mean in two analysis sets) would stop it, or, with the
  # same value, lose one output's rows.  bind_items() keeps them in the key,
  # stops on a statistic twice in one item and warns across items.
  if (several) code <- c(code, "", "ard <- bind_items(ards)")
  # (one report's program: an analysis set that is only its adsl_<set> is
  # made once, under that name; the study's keeps pop_* for every report)
  if (several) {
    attr(code, "data_names") <- do.call(rbind, unname(dnames))
    return(code)
  }
  out <- .ard_sub_names(.levels_where_read(.pop_identity(.pop_as_adata(code, ad$data_id)), lv1,
                                            meta = x$adam_meta, own = .levels_vars(ad$levels)),
                        x, one_ds, one_note)
  out <- structure(.data_tidy(out), renamed = attr(out, "renamed"))
  attr(out, "data_names") <- .data_names_renamed(one_dn, attr(out, "renamed"), x)
  attr(out, "renamed") <- NULL
  out
}

# Each analysis's data as the program names it at last: the names renamed
# <dataset>_sub; an analysis set that is its dataset as it is
# (.pop_identity()) the dataset
.data_names_renamed <- function(dn, renamed, x) {
  if (length(renamed)) {
    hit <- dn$data %in% names(renamed)
    dn$data[hit] <- unname(renamed[dn$data[hit]])
  }
  pops <- x$populations
  left <- startsWith(dn$data, "pop_")
  if (any(left) && !is.null(pops)) {
    k <- match(dn$data[left], paste0("pop_", .r_name(pops$population_id)))
    dn$data[left] <- ifelse(is.na(k), dn$data[left], .r_name(pops$dataset[k]))
  }
  rownames(dn) <- NULL
  dn
}

# The names of the data the program makes itself, in a report's code: an
# analysis set's (built as pop_<id>) and an analysis's own records (built
# as <dataset>_<set>, ...) become <dataset>_sub, numbered from the second
# of a dataset in the report (adsl_sub, adsl_sub2), past every name the
# report's code gives otherwise; a comment above each says what it is.
# A report's names mean one thing in its part only.
.ard_sub_names <- function(code, x, auto_ds, auto_note, reserved = NULL) {
  head <- regmatches(code, regexpr("^[A-Za-z.][A-Za-z0-9._]* <- ", code))
  defs <- unique(sub(" <- $", "", head))
  attr(code, "renamed") <- character()
  pops <- x$populations
  pop_obj <- paste0("pop_", .r_name(pops$population_id %||% character()))
  is_pop <- defs %in% pop_obj
  autos <- defs[!is_pop & defs %in% names(auto_ds)]
  old <- c(defs[is_pop], autos)
  if (!length(old)) return(code)
  taken <- union(setdiff(defs, old), reserved)
  new <- character()
  note <- character()
  for (d in old) {
    if (d %in% pop_obj) {
      k <- match(d, pop_obj)
      ds <- pops$dataset[k]
      note[[d]] <- paste0("the subjects. population ", pops$population_id[k],
                          if (!is.na(pops$label[k] %||% NA)) paste0(" (", pops$label[k], ")"))
    } else {
      ds <- auto_ds[[d]]
      note[[d]] <- auto_note[[d]]
    }
    base <- paste0(.r_name(ds), "_sub")
    nm <- base
    n <- 1L
    while (nm %in% c(taken, new)) {
      n <- n + 1L
      nm <- paste0(base, n)
    }
    new[[d]] <- nm
  }
  # (through marks: a new name may be an old one)
  word <- function(w) paste0("(^|[^A-Za-z0-9._])", gsub(".", "\\.", w, fixed = TRUE),
                             "(?=$|[^A-Za-z0-9._])")
  mark <- sprintf("\001%d\001", seq_along(old))
  for (i in seq_along(old)) {
    code <- gsub(word(old[i]), paste0("\\1", mark[i]), code, perl = TRUE)
    note <- gsub(word(old[i]), paste0("\\1", mark[i]), note, perl = TRUE)
  }
  for (i in seq_along(old)) {
    code <- gsub(mark[i], new[[old[i]]], code, fixed = TRUE)
    note <- gsub(mark[i], new[[old[i]]], note, fixed = TRUE)
  }
  out <- character()
  for (k in seq_along(code)) {
    hit <- which(startsWith(code[k], paste0(new, " <- ")))
    if (length(hit)) out <- c(out, .adata_comment(new[hit[1L]], note[[hit[1L]]]))
    out <- c(out, code[k])
  }
  attr(out, "renamed") <- new
  out
}

# One report's program: the code lists put on the data the analyses read
# (and those R reads by its own names), not on what they are made from --
# the levels are the same, a data's made again from its own records:
# set_levels(SEX = cl_sex, ...).
.levels_where_read <- function(code, levels,
                               first_an = match("# ---- analyses ----", code), meta = NULL,
                               own = character()) {
  if (!length(levels)) return(.adam_narrow_put(code, meta, own, first_an = first_an))
  pipe_lv <- paste0(" |>\n  ", .levels_step)
  flat_lv <- paste0(" |> ", .levels_step)
  def <- grepl("^[A-Za-z.][A-Za-z0-9._]* <- ", code)
  # the names the analyses read
  rest <- code[seq.int(first_an, length(code))]
  syms <- unique(unlist(lapply(rest, function(l)
    tryCatch(all.names(parse(text = l, keep.source = FALSE)),
             error = function(e) character()))))
  # a data that is another under a name of its own (`adsl_sub <- pop_saf`,
  # the study's program keeps pop_* for every report): what it names is
  # read too -- it has no step of its own to put the code lists on
  # (or the one call on another data, `adsl_sub <- status_levels(adsl_sub2)`: a
  # row of a `then` only; the data it calls on is read through it)
  alias <- "^([A-Za-z.][A-Za-z0-9._]*) <- (?:[A-Za-z.][A-Za-z0-9._:]*\\()?([A-Za-z.][A-Za-z0-9._]*)\\)?$"
  repeat {
    hit <- grepl(alias, code, perl = TRUE) & seq_along(code) < first_an &
      sub(alias, "\\1", code, perl = TRUE) %in% syms & !sub(alias, "\\2", code, perl = TRUE) %in% syms
    if (!any(hit)) break
    syms <- c(syms, sub(alias, "\\2", code[hit], perl = TRUE))
  }
  for (k in which(def & seq_along(code) < first_an)) {
    nm <- sub(" <- .*$", "", code[k])
    if (nm %in% syms) next
    code[k] <- sub(pipe_lv, "", sub(flat_lv, "", code[k], fixed = TRUE), fixed = TRUE)
    # a pipe of one step left: the call, as .make_code() writes it
    l <- strsplit(code[k], "\n", fixed = TRUE)[[1L]]
    if (length(l) == 2L && endsWith(l[1L], " |>") && startsWith(l[2L], "  ")) {
      src <- sub(" \\|>$", "", sub("^[^ ]+ <- ", "", l[1L]))
      code[k] <- .make_code(nm, src, trimws(l[2L]))
    }
  }
  .adam_narrow_put(.levels_put(code, levels), meta, c(names(levels), own), first_an)
}

# `name <- data |> call(...) |> steps`: the data piped into the call that
# takes it first (a call without it, as it is)
.data_pipe <- function(name, node, data, steps, pre = NULL) {
  a <- if (inherits(node, "tfl_cl")) node$args
  first <- if (length(a)) names(a)[1L] %||% ""
  if (identical(first, "") && .is_blank_head(a[[1L]], data)) {
    node$args <- a[-1L]
    return(.pipe_code(name, data, c(pre, list(.blank_head_step(a[[1L]])),
                                    list(node), steps)))
  }
  if (identical(first, "") && identical(a[[1L]], data) && !identical(data, "NULL")) {
    node$args <- a[-1L]
    return(.pipe_code(name, data, c(pre, list(node), steps)))
  }
  .pipe_code(name, node, steps)
}

# `data |> call(...)`: a call on the data, piped (an argument of
# bind_rows(), a call a line)
.piped <- function(node, data, pre = NULL) {
  a <- if (inherits(node, "tfl_cl")) node$args
  first <- if (length(a)) names(a)[1L] %||% ""
  # (`pre`: a step on the data before the call, a blank value made missing
  # first when the call does that: `data |> pre |> mutate(blank) |> call`)
  pre <- if (inherits(pre, "tfl_cl") || !is.list(pre)) pre else Filter(Negate(is.null), pre)
  pre <- if (length(pre)) paste0(gsub("\n", "\n  ", vapply(if (inherits(pre, "tfl_cl")) list(pre) else pre, .lay, "", lead = 2L),
                                      fixed = TRUE), " |>\n  ", collapse = "")
  if (identical(first, "") && .is_blank_head(a[[1L]], data)) {
    node$args <- a[-1L]
    return(paste0(data, " |>\n  ", pre,
                  gsub("\n", "\n  ", .lay(.blank_head_step(a[[1L]]), lead = 2L),
                       fixed = TRUE), " |>\n  ",
                  gsub("\n", "\n  ", .lay(node, lead = 4L), fixed = TRUE)))
  }
  if (!identical(first, "") || !identical(a[[1L]], data)) return(node)
  node$args <- a[-1L]
  paste0(data, " |>\n  ", pre, gsub("\n", "\n  ", .lay(node, lead = 4L), fixed = TRUE))
}

# The Total column counts the subjects of the groups the table shows: those
# with a value of every `by` column (not NA, not blank), as the columns' N
# (BIGN, bign_values()) counts them, so that its header and its percentages'
# denominator agree.  The step on the data ...
.by_shown_step <- function(by, den = FALSE) {
  b <- .split_bar(by)
  .cl("dplyr::filter", c(as.list(sprintf("!is.na(%s)", b)),
                         as.list(sprintf("!%s %%in%% \"\"", b)),
                         as.list(.once_cond(by, den))))
}

# ... and the call's `denominator`, when it is a data frame, narrowed to
# those subjects too (not a word, a number, nor no population)
.den_shown <- function(den, by) {
  # (a data's distinct subjects: the shown groups' first, then each once)
  if (inherits(den, "tfl_cl") && identical(den$fn, "dplyr::distinct")) {
    v <- tryCatch(eval(str2lang(sub("^dplyr::pick\\(dplyr::any_of\\((.*)\\)\\)$", "\\1", den$args[[2L]]))), error = function(e) NULL)
    v <- setdiff(v %||% den$args[[2L]], .split_bar(by))
    return(.adata_distinct(.den_shown(den$args[[1L]], by), v[1L], v[-1L]))
  }
  if (is.null(den) || !is.character(den) || length(den) != 1L ||
      grepl("^(\"|[0-9]|NULL$)", den)) return(den)
  .cl("dplyr::filter", c(list(den), .by_shown_step(by, den = TRUE)$args))
}

# (the `denominator` argument as a named one, or as the unnamed text
# `denominator = x` of the method's defaults and of the row's `args`)
.den_by_shown <- function(node, by) {
  i <- match("denominator", names(node$args))
  if (!is.na(i)) node$args[[i]] <- .den_shown(node$args[[i]], by)
  rx <- "^denominator\\s*=\\s*"
  for (j in which(vapply(node$args, function(a) is.character(a) && length(a) == 1L &&
                           grepl(rx, a), NA))) {
    node$args[[j]] <- .den_shown(sub(rx, "", node$args[[j]]), by)
    nm <- names(node$args) %||% rep("", length(node$args))
    nm[j] <- "denominator"
    names(node$args) <- nm
  }
  node
}

# One analysis: `.ard_<id> <- call |> ... |> tag_ard(...)`, its label a
# comment above it
.ard_analysis_lines <- function(x, r, keys, subj, data, name) {
  pid <- r$population_id
  pop <- if (!is.na(pid)) paste0("pop_", .r_name(pid))
  pop_name <- if (is.null(pop)) "NULL" else pop
  given <- c(.args_given(r$args), if (!is.na(r$strata)) "strata",
             if (!is.na(r$denominator)) "denominator")
  has <- function(arg) arg %in% given
  k <- .method_key(r$method, keys)
  kind <- if (is.na(k)) "" else keys$kind[k]
  call_fn <- if (is.na(k)) r$method else keys$call[k]
  form <- .method_form(keys, k, call_fn)
  den <- .den_code(r$denominator, x, pop, subj, population = pop_name, by = r$by, r = r)
  # (its method's, its own over them, a set it names opened:
  # R/format_sets.R; a parameter's own formats: steps after the format step)
  pf <- .analysis_fmt_param(r, keys, x, k)
  fmt <- pf$fmt
  # the formats in the call (fmt_fun), when the function takes them and
  # nothing changes the ARD after it; else after it (fmt_ard())
  fmt_fun <- .call_fmt_fun(r, keys, given, fmt)
  lv <- attr(x, "levels")[[r$output_id]]
  node <- .analysis_node(r, keys, subj, has, den, data = data,
                         population = pop_name, fmt_fun = fmt_fun,
                         codelists = .adam_listed(lv, x$adam_meta, .analysis_ds(x, r)))
  # overall: the same call without its by too, bound under it -- cards'
  # overall rows, no group, which a table reads as its Total column
  total <- isTRUE(.ard_yes(r$overall %||% NA)) && !is.na(r$by) &&
    !identical(form, "code")
  if (total) {
    r0 <- r
    r0$by <- NA
    node0 <- .analysis_node(
      r0, keys, subj, has, den, data = data, population = pop_name,
      fmt_fun = fmt_fun, codelists = .adam_listed(lv, x$adam_meta, .analysis_ds(x, r)))
    if (!identical(form, "subjects")) {
      node0 <- .den_by_shown(node0, r$by)
      node <- .cl("dplyr::bind_rows", list(.piped(node, data),
                                           .piped(node0, data, pre = .by_shown_step(r$by))))
    }
  }
  keep <- if (!kind %in% c("continuous", "categorical", "missing") &&
              !identical(form, "subjects"))
    .split_bar(r$statistics)
  ps <- .post_fmt_split(c(.post_steps(x, r), pf$steps))
  # (a rate's interval on a group of no record: no value, no error)
  empty <- if (identical(call_fn, "cardx::ard_categorical_ci") && !is.na(r$by) &&
               is.character(data) && grepl("^[A-Za-z.][A-Za-z0-9._]*$", data)) {
    list(.cl("empty_arms_na", list(data, .c_str(.split_bar(r$by)))))
  }
  steps <- c(ps$before, empty,
             if (length(keep)) list(.cl("keep_stats", list(.cl("c", q(keep))))),
             list(.fmt_step(fmt, !is.null(fmt_fun))), ps$after, .relevel_step(x, r),
             list(.tag_step(r$analysis_id, pid)))
  # every analysis says its id above it; its label too when it has one
  comment <- if (!is.na(r$label)) .as_comment(sprintf("%s: %s", r$analysis_id, r$label)) else
    sprintf("# %s", r$analysis_id)
  if (total) comment <- c(comment, "# (and the Total column: the same call without `by`)")
  if (identical(form, "subjects")) {
    # a subject-level flag: has the subject any record of the data?
    flag <- if (length(.split_bar(r$variables))) .split_bar(r$variables)[1L] else
      make.names(r$analysis_id)
    # (the subjects of the analysis set as the report's data keeps them --
    # its subset applied --, not the whole set; with no analysis set, a
    # data of subjects is its own: SR0944's rows on the subjects)
    base <- .adata_subjects_of(x$analysis_data, .data_col(r))
    own_subjects <- FALSE
    if (is.null(base)) {
      # (no data row it keeps the subjects of: a data made from the analysis
      # set's own dataset -- the subjects -- is the subjects, its subset
      # applied, not the whole set)
      pop_ds <- if (!is.na(pid)) x$populations$dataset[x$populations$population_id == pid][1L]
      ds <- .analysis_ds(x, r)
      own <- !is.null(pop) && length(pop_ds) == 1L && !is.na(pop_ds) &&
        length(ds) == 1L && identical(ds, pop_ds)
      # (only an item with condition rows takes the data itself: any other
      # keeps the set's subjects, so a denominator is the set's)
      of_set <- !is.null(pop) && !(own && !is.na(.data_col(r)) && !is.null(.item_conditions(r)))
      base <- if (of_set) pop else if (is.na(.data_col(r))) data else .data_col(r)
      # (never the records: with no subjects' row and no set, the denominator's
      # subjects when it is a row of subjects, else the data's own, each once in a
      # group; a set with several rows a subject, its subjects)
      g <- c(.split_bar(r$by), .split_bar(r$strata %||% NA), .split_bar(r[["shown_by"]] %||% NA))
      if (!(if (of_set) .pop_one_row(x, pid) else .item_one_row(x, r, subj, g))) {
        den_id <- r$denominator %||% NA
        own_subjects <- of_set || !(den_id %in% x$analysis_data$data_id && .adata_one_row(x$analysis_data, den_id, subj, g))
        base <- if (own_subjects) .adata_distinct(base, subj, g) else den_id
      }
      # (the subjects with a record, SR1275, on a data row of the set's
      # whole subjects: that row, not a second copy of the set)
      if (identical(r$analysis_id, .any_record_id) &&
          .any_record_whole_set(x$analysis_data, x$populations, .data_col(r))) base <- .data_col(r)
    }
    # (the Total of a data's own subjects: one under two groups once)
    once <- if (own_subjects) .cl("dplyr::distinct", c(
      as.list(unique(c(subj, if (!total) .split_bar(r$by), .split_bar(r$strata %||% NA)))), .keep_all = "TRUE"))
    mark <- sprintf("dplyr::mutate(%s = %s %%in%% %s$%s)", flag, subj, data, subj)
    # (a subject under several treatments: in a group only by that group's
    # records; the Total, without the group, by any of them)
    gk <- .group_keys(x$analysis_data, .data_col(r), .split_bar(r$by), subj)
    mark_group <- if (length(gk)) {
      k <- c(subj, gk)
      sprintf("dplyr::mutate(%s = paste(%s) %%in%% paste(%s))", flag, paste(k, collapse = ", "),
              paste0(data, "$", k, collapse = ", "))
    }
    # (an item's Total call, of a report whose subjects may stand in several
    # groups: each subject once, R/ard_own_groups.R)
    shown <- r[["shown_by"]]
    if (!is.null(.ctx("once")) && !is.null(shown) && !is.na(shown)) {
      return(c(comment, .pipe_code(name, base, c(list(mark_group %||% mark, .by_shown_step(shown, den = TRUE)),
                                                 list(.den_by_shown(node, shown)), steps))))
    }
    if (!total) {
      each <- if (own_subjects && !is.null(shown) && !is.na(shown)) list(.by_shown_step(shown), once)
      return(c(comment, .pipe_code(name, base, c(list(mark_group %||% mark), each, list(node), steps))))
    }
    # with the Total column: the subjects flagged first, then counted by
    # the groups and without them, bound
    flagged <- paste0(name, "_subjects")
    on <- function(n, pre = NULL) {
      n$args <- c(list(flagged), n$args)
      .piped(n, flagged, pre = pre)
    }
    return(c(comment, .pipe_code(flagged, base, list(mark)),
             .pipe_code(name, .cl("dplyr::bind_rows", list(
               on(node, mark_group), on(.den_by_shown(node0, r$by), list(.by_shown_step(r$by, den = TRUE), once)))), steps)))
  }
  if (identical(form, "code")) {
    # the SPEC's code, its `data` and `population` the program's
    # (.code_piece(): one expression as it is, else in a scope of its own)
    return(c(comment, .code_piece(r$code, name, "last",
                                  binds = c(data = data, population = pop_name),
                                  steps = steps)))
  }
  # an analysis that is a call: written from its calls (.ard_analysis_call(),
  # the list the YAML spec's run reads too: R/spec_ard.R)
  .ard_call_lines(.ard_analysis_call(x, r, keys, subj, data = data), r, data, name)
}

# An analysis data that is an analysis set and nothing else (`adsl_sub <-
# pop_saf`), when the set is used for nothing else in the program: made
# once, under the data's name, where the analysis data are
# (`adsl_sub <- adsl |> dplyr::filter(SAFFL == "Y") |> ...`), and no pop_saf.
.pop_as_adata <- function(code, data_ids) {
  rx <- "^([A-Za-z.][A-Za-z0-9._]*) <- (pop_[A-Za-z0-9._]+)$"
  # (or the set's subjects narrowed further: `adsl_sub <- pop_saf |>
  # filter(PART == "Part 1")`, the set's own steps then these)
  rx_pipe <- "^([A-Za-z.][A-Za-z0-9._]*) <- (pop_[A-Za-z0-9._]+) \\|>\n"
  # (one step, in one call: `adsl_sub <- filter(pop_saf, PART == "Part 1")`)
  rx_call <- paste0("^([A-Za-z.][A-Za-z0-9._]*) <- ([A-Za-z_.][A-Za-z0-9._:]*)",
                    "\\((pop_[A-Za-z0-9._]+), (.*)\\)$")
  one <- grepl(rx_call, code) & !grepl("\n", code, fixed = TRUE)
  code[one] <- sub(rx_call, "\\1 <- \\3 |>\n  \\2(\\4)", code[one])
  drop <- integer()
  for (k in rev(grep(paste0(rx, "|", rx_pipe), code))) {
    piped <- grepl(rx_pipe, code[k])
    head <- if (piped) sub("\n.*$", "", code[k]) else code[k]
    d <- sub("^([^ ]+) <- .*$", "\\1", head)
    p <- sub("^[^ ]+ <- (pop_[A-Za-z0-9._]+).*$", "\\1", head)
    if (!d %in% data_ids) next
    def <- which(startsWith(code, paste0(p, " <- ")))
    if (length(def) != 1L) next
    word <- paste0("(^|[^A-Za-z0-9._])", gsub(".", "\\.", p, fixed = TRUE), "($|[^A-Za-z0-9._])")
    if (any(grepl(word, code[-c(k, def)]))) next
    # (a report's own code reads the set as <dataset>_sub -- the name the
    # set's object gets -- so the set stays an object of its own)
    ds <- tryCatch(all.vars(parse(text = code[def], keep.source = FALSE)[[1L]][[3L]])[1L],
                   error = function(e) NA_character_)
    if (is.na(ds)) next
    # (the name the set's object gets: <dataset>_sub, the second set of a
    # dataset <dataset>_sub2 ...)
    defs <- grep(paste0("^pop_[A-Za-z0-9._]+ <- .*\\b", ds, "\\b"), code)
    nm <- paste0(.r_name(ds), "_sub", if (match(def, defs, nomatch = 1L) > 1L) match(def, defs))
    sub_word <- paste0("(^|[^A-Za-z0-9._])", gsub(".", "\\.", nm, fixed = TRUE), "($|[^A-Za-z0-9._])")
    # (the data that is itself `<dataset>_sub` is that object: merged)
    if (!identical(d, paste0(.r_name(ds), "_sub")) && any(grepl(sub_word, code[-c(k, def)]))) next
    if (!piped) {
      code[k] <- paste0(d, substring(code[def], nchar(p) + 1L))
    } else {
      set <- .pipe_of(substring(code[def], nchar(p) + 5L))
      if (is.null(set)) next
      rest <- sub("^[^\n]*\n", "", code[k])
      steps <- strsplit(set, " |>\n", fixed = TRUE)[[1L]]
      # (its code lists once, at the end: the subjects' steps put them -- when
      # they do not, a row of a `then` only (page_by's page_subjects()), the
      # set's stay, or the subjects lose their code lists' order)
      if (grepl(.levels_step, rest, fixed = TRUE)) steps <- steps[steps != paste0("  ", .levels_step)]
      set <- paste(steps, collapse = " |>\n")
      # (the set's condition and the subset are two filter() calls)
      code[k] <- paste0(d, " <- ", set, " |>\n", rest)
    }
    drop <- c(drop, def)
  }
  # a pipe of one step: the call, as .make_code() writes it
  for (k in which(one)) {
    l <- strsplit(code[k], "\n", fixed = TRUE)[[1L]]
    if (length(l) == 2L && endsWith(l[1L], " |>")) {
      code[k] <- .make_code(sub(" <- .*$", "", l[1L]),
                            sub(" \\|>$", "", sub("^[^ ]+ <- ", "", l[1L])), trimws(l[2L]))
    }
  }
  if (length(drop)) code <- code[-drop]
  # a populations section with nothing left in it goes
  h <- which(code == "# ---- populations ----")
  if (length(h) && (h == length(code) || !nzchar(code[h + 1L]))) {
    code <- code[-c(if (h > 1L && !nzchar(code[h - 1L])) h - 1L, h)]
  }
  code
}

# A data's definition (the right of `<-`) as a pipe: `adsl |>\n  filter(...)`
# from `filter(adsl, ...)` or a pipe as it is; NULL when it is neither
.pipe_of <- function(rhs) {
  if (grepl("^[A-Za-z.][A-Za-z0-9._]*( \\|>\n.*)?$", rhs)) return(rhs)
  one <- "^([A-Za-z_.][A-Za-z0-9._:]*)\\(([A-Za-z.][A-Za-z0-9._]*), (.*)\\)$"
  if (!grepl("\n", rhs, fixed = TRUE) && grepl(one, rhs)) {
    return(paste0(sub(one, "\\2", rhs), " |>\n  ", sub(one, "\\1(\\3)", rhs)))
  }
  NULL
}

# An analysis set that is its dataset as it is (`pop_enr <- adsl`: no
# condition, nothing derived) is not an object of its own: the dataset is
# read under its name, and a populations section left empty goes.
.pop_identity <- function(code) {
  rx <- "^(pop_[A-Za-z0-9._]+) <- ([A-Za-z.][A-Za-z0-9._]*)$"
  for (k in rev(grep(rx, code))) {
    # a pipe goes on below it: not the dataset as it is
    if (k < length(code) && grepl("^ ", code[k + 1L])) next
    p <- sub(rx, "\\1", code[k])
    d <- sub(rx, "\\2", code[k])
    word <- paste0("(^|[^A-Za-z0-9._])", gsub(".", "\\.", p, fixed = TRUE),
                   "(?=$|[^A-Za-z0-9._])")
    code <- code[-k]
    code <- gsub(word, paste0("\\1", d), code, perl = TRUE)
  }
  h <- which(code == "# ---- populations ----")
  for (i in rev(h)) {
    if (i == length(code) || !nzchar(code[i + 1L])) {
      code <- code[-c(if (i > 1L && !nzchar(code[i - 1L])) i - 1L, i)]
    }
  }
  code
}

# The functions that run other analyses: an analysis row whose `parent`
# names a row with one of these as its method is run inside it.
.ard_wrappers <- c("cards::ard_stack", "cards::ard_strata",
                   "cards::ard_pairwise")

# The method keywords of those functions (since 2026-11-05): `stack`,
# `subgroups` and `pairwise` are the functions by other names.
.ard_wrapper_keywords <- c(stack = "cards::ard_stack",
                           subgroups = "cards::ard_strata",
                           pairwise = "cards::ard_pairwise")

# a method as the function it calls when it is one of the wrappers' keywords;
# any other method as it is
.wrapper_call <- function(m) {
  k <- !is.na(m) & m %in% names(.ard_wrapper_keywords)
  m[k] <- unname(.ard_wrapper_keywords[m[k]])
  m
}

# One analysis that runs others (its `parent` rows), as the call a person
# writes: cards::ard_stack(data, .by = ARM, ard_summary(...), ...).
# The rows inside take the parent's data, analysis set and condition; in a
# stack, its by too.  Each variable's rows are tagged with the analysis that
# computed them, the stack's own (the by counts, the total N) with the
# parent's id; inside ard_strata() / ard_pairwise() the one analysis's id.
.ard_wrapper_lines <- function(x, r, kids, keys, subj, data, name) {
  r$method <- .wrapper_call(r$method)
  pid <- r$population_id
  pop <- if (!is.na(pid)) paste0("pop_", .r_name(pid))
  pop_name <- if (is.null(pop)) "NULL" else pop
  stack <- identical(r$method, "cards::ard_stack")
  pairwise <- identical(r$method, "cards::ard_pairwise")
  # formats: a row's own, for its own variables
  fmt <- character()
  groups <- c(r$by, if (!stack) r$strata)
  r$formats <- .wrapper_formats(r, groups, r$output_id)
  for (j in seq_len(nrow(kids))) {
    kids$formats[j] <- .wrapper_formats(kids[j, ], c(groups, kids$by[j]), r$output_id)
    kr <- kids[j, ]
    k <- .method_key(kr$method, keys)
    # (a set it names opened, for its own variables: the stack's formats
    # are by variable)
    f <- .analysis_fmt(kr, keys, x, k)
    attr(f, "fmtsets") <- NULL
    if (stack && any(!grepl(":", names(f), fixed = TRUE))) {
      plain <- !grepl(":", names(f), fixed = TRUE)
      vv <- .split_bar(kr$variables)
      f <- c(f[!plain], unlist(lapply(vv, function(v)
        stats::setNames(f[plain], paste0(v, ":", names(f)[plain])))))
    }
    fmt <- c(fmt, f)
  }
  # (the wrapper's own: a set it names reaches its continuous analyses'
  # variables, R/format_sets.R)
  own <- .parse_formats(r$formats)
  if (any(.fmtset_name_ok(own[!is.na(own)]))) {
    ck <- vapply(seq_len(nrow(kids)), function(j) {
      k <- .method_key(kids$method[j], keys)
      !is.na(k) && identical(keys$kind[k], "continuous")
    }, NA)
    cr <- kids[ck, , drop = FALSE]
    own <- .fmtset_resolve(own, unique(unlist(lapply(cr$variables, .split_bar))), "continuous",
                           unique(unlist(lapply(seq_len(nrow(cr)), function(j) .fmtset_stats(cr[j, ])))),
                           x$format_sets, sprintf("%s / %s", r$output_id, r$analysis_id))
    attr(own, "fmtsets") <- NULL
  }
  fmt <- c(own, fmt)
  fmt <- fmt[!duplicated(names(fmt), fromLast = TRUE)]
  given_of <- function(kr) c(.args_given(kr$args), if (!is.na(kr$strata)) "strata",
                             if (!is.na(kr$denominator)) "denominator")
  # each analysis's formats in its call (fmt_fun), when every one takes
  # them; not inside ard_pairwise() (a list of ARDs), nor when `post`
  # changes the ARD after
  fmt_funs <- if (!pairwise && is.na(r$post)) lapply(seq_len(nrow(kids)), function(j) {
    kr <- kids[j, ]
    kr$post <- NA
    f <- fmt
    # in a stack, a variable's own formats go to its analysis's call (the
    # rest, the stack's own rows, after it)
    if (stack) f <- f[!grepl(":", names(f), fixed = TRUE) |
                        sub(":.*$", "", names(f)) %in% .split_bar(kr$variables)]
    .call_fmt_fun(kr, keys, given_of(kr), f)
  })
  in_call <- length(fmt_funs) > 0L && !any(vapply(fmt_funs, is.null, NA))
  child <- function(kr, fmt_fun) {
    given <- given_of(kr)
    has <- function(arg) arg %in% given
    den <- .den_code(kr$denominator, x, pop, subj, population = pop_name, by = kr$by,
                     # (its data is its parent's)
                     r = utils::modifyList(kr, list(data = .data_col(r), dataset = r$dataset, population_id = pid)))
    if (stack && stack_total) den <- .den_shown(den, r$by)
    if (stack) kr$by <- NA
    .analysis_node(kr, keys, subj, has, den,
                   data = if (stack) NULL else ".x",
                   population = pop_name,
                   fmt_fun = if (in_call) fmt_fun)
  }
  # (a stack's Total column, its .overall: the subjects of the groups only,
  # in its data and its denominators, as the headings' N counts them)
  stack_total <- stack && !is.na(r$by) && isTRUE(.ard_yes(r$overall %||% NA))
  if (stack_total) data <- .cl("dplyr::filter", c(list(data), .by_shown_step(r$by)$args))
  bodies <- lapply(seq_len(nrow(kids)), function(j)
    child(kids[j, ], fmt_funs[[j]]))
  tilde <- function(b) if (inherits(b, "tfl_cl")) .cl(paste("~", b$fn), b$args) else
    paste("~", b)
  node <- .cl(r$method, c(
    list(data),
    if (stack && !is.na(r$by)) list(.by = .vars(r$by)),
    if (!stack && identical(r$method, "cards::ard_strata")) c(
      if (!is.na(r$by)) list(.by = .vars(r$by)),
      if (!is.na(r$strata)) list(.strata = .vars(r$strata))),
    if (pairwise) list(variable = .vars(r$variables)),
    if (stack) bodies else list(.f = tilde(bodies[[1L]])),
    # overall: the stack again without its .by (a Total column)
    if (stack && !is.na(r$by) && isTRUE(.ard_yes(r$overall %||% NA)))
      list(.overall = "TRUE"),
    as.list(.split_args(r$args))))
  # ard_stack()'s own rows (the by counts, the total N) take no fmt_fun:
  # theirs after it, the analyses' variables skipped (formatted in their
  # calls).  With .missing, the stack's missing rows are of those variables
  # too: all after it, as in the calls.
  skip <- if (in_call && stack) {
    if (".missing" %in% .args_given(r$args)) character() else
      unique(unlist(lapply(kids$variables, .split_bar)))
  }
  post_fmt <- if (length(skip)) fmt[!grepl(":", names(fmt), fixed = TRUE) |
                                      !sub(":.*$", "", names(fmt)) %in% skip] else fmt
  keep <- if (!stack) {
    k <- .method_key(kids$method[1L], keys)
    kind <- if (is.na(k)) "" else keys$kind[k]
    if (!kind %in% c("continuous", "categorical", "missing"))
      .split_bar(kids$statistics[1L])
  }
  tag <- if (stack) {
    # each analysis's variables (an analysis's id once)
    an <- lapply(split(seq_len(nrow(kids)), factor(kids$analysis_id,
                                                   unique(kids$analysis_id))),
                 function(j) unlist(lapply(kids$variables[j], .split_bar)))
    .tag_step(r$analysis_id, pid, an)
  } else .tag_step(kids$analysis_id[1L], pid)
  ps <- .post_fmt_split(.post_steps(x, r))
  steps <- c(ps$before,
             if (length(keep)) list(.cl("keep_stats", list(.cl("c", q(keep))))),
             list(.fmt_step(post_fmt, in_call && !stack,
                            skip = if (stack && in_call) skip)),
             ps$after, .relevel_step(x, r), list(tag))
  lbl <- if (!is.na(r$label)) paste0(": ", r$label) else ""
  c(.as_comment(sprintf("%s%s (runs %s)", r$analysis_id, lbl,
                        paste(kids$analysis_id, collapse = ", "))),
    .data_pipe(name, node, data, steps))
}

# ---- an analysis as calls (the YAML spec's generators) -----------------------

# One analysis as the calls the program makes of it, for the generators of
# the YAML spec (S1's pipeline; the same pieces .ard_analysis_lines() writes
# as text): `call`, the analysis's call on the data -- `fn` ("cards::
# ard_summary", or the method as given) and `args` (named; a value is the
# R text it is written as, a tfl_r, or a nested call); `steps`, the calls
# after it in the pipe (post, keep_stats, fmt_ard, tag_ard), each the same
# shape; `overall` TRUE when the call is bound with itself without `by`
# (the Total column); `code`, the row's own R (a tfl_r) for a `custom`
# method, with `call` NULL.
.ard_analysis_call <- function(x, r, keys, subj, data = "data") {
  pid <- r$population_id
  pop <- if (!is.na(pid)) paste0("pop_", .r_name(pid))
  pop_name <- if (is.null(pop)) "NULL" else pop
  given <- c(.args_given(r$args), if (!is.na(r$strata)) "strata",
             if (!is.na(r$denominator)) "denominator")
  has <- function(arg) arg %in% given
  k <- .method_key(r$method, keys)
  kind <- if (is.na(k)) "" else keys$kind[k]
  call_fn <- if (is.na(k)) r$method else keys$call[k]
  form <- .method_form(keys, k, call_fn)
  den <- .den_code(r$denominator, x, pop, subj, population = pop_name, by = r$by, r = r)
  # (its method's, its own over them, a set it names opened:
  # R/format_sets.R; a parameter's own formats: steps after the format step)
  pf <- .analysis_fmt_param(r, keys, x, k)
  fmt <- pf$fmt
  fmt_fun <- .call_fmt_fun(r, keys, given, fmt)
  lv <- attr(x, "levels")[[r$output_id]]
  node <- .analysis_node(r, keys, subj, has, den, data = data,
                         population = pop_name, fmt_fun = fmt_fun,
                         codelists = .adam_listed(lv, x$adam_meta, .analysis_ds(x, r)))
  overall <- isTRUE(.ard_yes(r$overall %||% NA)) && !is.na(r$by) &&
    !nzchar(form)
  keep <- if (!kind %in% c("continuous", "categorical", "missing") &&
              !identical(form, "subjects"))
    .split_bar(r$statistics)
  ps <- .post_fmt_split(c(.post_steps(x, r), pf$steps))
  steps <- c(ps$before,
             if (length(keep)) list(.cl("keep_stats", list(.cl("c", q(keep))))),
             list(.fmt_step(fmt, !is.null(fmt_fun))), ps$after, .relevel_step(x, r),
             list(.tag_step(r$analysis_id, pid)))
  steps <- lapply(steps, .cl_as_call)
  if (identical(form, "code")) {
    return(list(call = NULL, code = tfl_r(as.character(node)), steps = steps,
                overall = FALSE, population = pop_name))
  }
  # (`shown_by`: an item's Total call, the groups' by it is without: the
  # subjects with a value of it only)
  shown <- r[["shown_by"]]
  shown <- if (!is.null(shown) && !is.na(shown)) shown
  if (!is.null(shown)) node <- .den_by_shown(node, shown)
  list(call = .cl_as_call(node), code = NULL, steps = steps, overall = overall,
       population = pop_name, by = if (overall) r$by, shown_by = shown,
       once = .bign_once(x, r, subj, shown))
}

# The step before the headings' N (BIGN) on a data row that may have several
# records a subject: each subject once in each group (and, the Total, once)
.bign_once <- function(x, r, subj, shown = NULL) {
  if (!identical(as.character(r$analysis_id), .bign_id)) return(NULL)
  g <- unique(c(.split_bar(r$by), .split_bar(r$strata %||% NA), .split_bar(r$variables)))
  if (.item_one_row(x, r, subj, c(g, .split_bar(shown %||% NA)))) return(NULL)
  .cl("dplyr::distinct", c(as.list(unique(c(subj, g))), .keep_all = "TRUE"))
}

# a .cl() node as list(fn, args): an argument that is R text becomes a
# tfl_r, a nested node a list(fn, args) of its own; a step written as text
# ("dplyr::filter(x)") is parsed into one
.cl_as_call <- function(node) {
  if (is.character(node) && length(node) == 1L) {
    e <- tryCatch(str2lang(node), error = function(e) NULL)
    if (is.call(e)) {
      fn <- paste(deparse(e[[1L]]), collapse = "")
      a <- as.list(e)[-1L]
      args <- lapply(a, function(v) tfl_r(paste(deparse(v), collapse = "\n")))
      # (`text`: the step as it was written, which the program writes)
      return(list(fn = fn, args = args, text = node))
    }
    return(list(fn = NULL, args = list(), code = tfl_r(node)))
  }
  args <- lapply(node$args, function(a) {
    if (inherits(a, "tfl_cl")) .cl_as_call(a) else tfl_r(as.character(a))
  })
  list(fn = node$fn, args = args)
}

# the call back as a .cl() node (for checking: its layout is the program's)
.call_as_cl <- function(cl) {
  .cl(cl$fn, lapply(cl$args, function(a) {
    if (is.list(a) && !inherits(a, "tfl_r") && !is.null(a$fn)) .call_as_cl(a) else as.character(a)
  }))
}

# ---- condition-defined groups (the ARS's grouping factors) ------------------
#
# An analysis with `groups` runs once in each level of each group the
# definition's `groups` sheet defines -- a level a condition on its data, the
# levels free to overlap ("1 or 2", ">= 3 months") -- and each level's rows
# say it in group2 / group2_level, in the definition's order.  Written as a
# list of the conditions and a loop over them, to be read and changed by
# hand: the analysis's own code inside, its data `data` and its ARD `ard`.
.ard_groups_lines <- function(x, r, inner, data, name) {
  gd <- x$groups
  ids <- .split_bar(r$groups)
  defs <- lapply(ids, function(g) gd[gd$group_id == g, , drop = FALSE])
  tab_name <- paste0(name, "_conditions")
  fun_name <- paste0(name, "_one")
  glabel <- function(d) if (!is.na(d$label[1L])) d$label[1L] else d$group_id[1L]
  # a row of the table: group, level, where (a level of no name, the whole
  # group's "All", is "" here; a blank condition is TRUE)
  rows <- unlist(lapply(defs, function(d) {
    vapply(seq_len(nrow(d)), function(k) {
      w <- d$where[k]
      lv <- if (is.na(d$level[k])) "" else d$level[k]
      f <- c(q(glabel(d)), q(lv), q(if (is.na(w) || !nzchar(trimws(w))) "TRUE" else w))
      one <- paste0("  ", paste(f, collapse = ", "), ",")
      # (a row too long for a line: a field a line, a tribble's row is not
      # bound to one)
      if (nchar(one) > 100L) paste0("  ", f, ",", collapse = "\n") else one
    }, "")
  }))
  rows[length(rows)] <- sub(",$", "", rows[length(rows)])
  inner <- unlist(strsplit(inner, "\n", fixed = TRUE))
  c(sprintf("# %s: in each level of %s (group2 / group2_level)", r$analysis_id,
            paste(ids, collapse = ", ")),
    sprintf("%s <- dplyr::tribble(", tab_name),
    "  ~group, ~level, ~where,",
    rows,
    ")",
    sprintf("%s <- function(group, level, where) {", fun_name),
    sprintf("  data <- dplyr::filter(%s, !!rlang::parse_expr(where))", data),
    paste0("  ", inner),
    "  dplyr::mutate(ard, group2 = group, group2_level = list(level))",
    "}",
    sprintf("%s <- purrr::pmap(%s, %s) |>", name, tab_name, fun_name),
    "  dplyr::bind_rows()")
}

# ---- a template's analysis item: its own keys ----
# (the columns tfl_template_resolve() fills: params, conditions, derive,
# levels, type; a sheet without them reads as before)

# A cell of an item's column, or NA when the sheet has none
.item_cell <- function(r, col) {
  v <- r[[col]]
  if (is.null(v) || is.list(v) || !length(v) || is.na(v[1L]) ||
      !nzchar(trimws(v[1L]))) return(NA_character_)
  as.character(v[1L])
}

# The R names the program gives the report's items (one builder: the ARD
# program and tfl_output_objects() both call these).  An ARD or a value
# item: .ard_<its id, lower case, other characters _>, made unique against
# `taken` (_1, _2 ...); a model item: its id, lower case.  `given`: the
# names the items write (`name:`, NA for none), used as they are; the others
# get the default, made unique against them too (B-5: the program and
# tfl_output_objects() read the names here, so they cannot differ).
.ard_item_names <- function(ids, taken = character(), given = NULL) {
  if (is.null(given)) given <- rep(NA_character_, length(ids))
  have <- !is.na(given)
  taken <- c(taken, given[have])
  nm <- make.unique(c(taken, paste0(".ard_", gsub("[^a-z0-9]+", "_", tolower(ids[!have])))), sep = "_")
  given[!have] <- if (length(taken)) nm[-seq_along(taken)] else nm
  given
}

# The items' own names (`name:`) and inputs (`from:`) of the analyses
# `a`, NA where an item has none (a sheet without the columns: none)
.item_names_given <- function(a) {
  vapply(seq_len(nrow(a)), function(i) .item_cell(a[i, , drop = FALSE], "name"), "")
}
.item_froms_given <- function(a) {
  vapply(seq_len(nrow(a)), function(i) .item_cell(a[i, , drop = FALSE], "from"), "")
}

# An item with `from:` takes its input from that object (the pipe), not
# from a dataset it makes itself; it has no parent (a nested item is a part
# of its parent's call: no object of its own).  Stops on what it cannot say.
.ard_from_check <- function(r) {
  who <- sprintf("analysis item %s", r$analysis_id)
  if (!is.na(.item_cell(r, "parent")) &&
      (!is.na(.item_cell(r, "from")) || !is.na(.item_cell(r, "name")))) {
    .ard_stop(sprintf(paste0("`name:` / `from:` on a nested item (%s, in %s) cannot be written: ",
                             "it is a part of its parent's call, not an object of its own; ",
                             "put them on the parent."), r$analysis_id, r$parent))
  }
  if (is.na(.item_cell(r, "from"))) return(invisible())
  own <- c("data", "dataset", "records", "where")
  bad <- own[!vapply(own, function(k) is.na(.item_cell(r, k)), NA)]
  if (length(bad)) {
    .ard_stop(sprintf(paste0("%s has `from:` and `%s`: `from:` is its input (the pipe), so it makes ",
                             "no data of its own; drop one of them."),
                      who, paste(bad, collapse = "`, `")))
  }
  invisible()
}
.ard_model_name <- function(id, avoid = character()) {
  make.unique(c(avoid, make.names(tolower(id))), sep = "_")[length(avoid) + 1L]
}

# One top item of a report (row `i` of its items `a`) as its program's
# lines, its data the object `dname`: the one writer of an item, in the ARD
# program and -- a value or a model -- in the report's (SR1202, SR1203).
# `name`: the name of an item that makes an ARD; `avoid`: the names taken.
# list(lines, name, avoid)
.ard_item_made <- function(x, a, i, dname, name, avoid, keys, subj) {
  r <- a[i, ]
  par <- a$parent %||% rep(NA_character_, nrow(a))
  kids <- which(!is.na(par) & par == r$analysis_id & a$output_id == r$output_id)
  # (a series function as the method, with a key tflspec reads written
  # for it at the row's top level: stops, #1103)
  .series_row_check_in(x, r)
  cond <- .item_conditions(r)
  type <- .item_type(r)
  # a value's or a model's name: its `name:`, else from its id (fit)
  if (type != "ard") {
    given <- .item_cell(r, "name")
    if (is.na(given)) given <- .ard_model_name(r$analysis_id, avoid)
    avoid <- c(avoid, given)
  }
  pre <- character()
  # (subjects in several groups, a pooled one: what is of all the groups
  # counts each subject once, R/ard_own_groups.R)
  s <- .own_groups(x$analysis_data, .data_col(r))
  once <- NULL
  if (!is.null(s)) {
    old <- .ctx_set(list(once = list(subjects = s, id = subj)))
    on.exit(.ctx_set(old), add = TRUE)
    once <- .once_item(r, dname, name, s, subj, unique(unlist(lapply(a$by[a$output_id == r$output_id], .split_bar))), keys)
    r <- once$r
  } else {
    # (a subject under several treatments, a report with a Total column)
    s <- if (any(vapply(a$overall[a$output_id == r$output_id], function(v) isTRUE(.ard_yes(v)), NA))) {
      .period_groups(x, a, r, subj)
    }
    if (!is.null(s)) {
      mk <- .method_key(r$method, keys)
      kind <- keys$kind[mk]
      # (a method that takes the subject's variable, `id = <id>`: nested counts, the worst
      # level; it counts a subject once by itself and reads all its records)
      by_id <- grepl("<id>", keys$defaults[mk], fixed = TRUE)
      old <- .ctx_set(list(once = list(subjects = s, id = subj, records = !identical(s, .data_col(r)),
                                       categories = identical(kind, "categorical") && !by_id,
                                       values = identical(kind, "continuous"))))
      on.exit(.ctx_set(old), add = TRUE)
      once <- list(post = .once_bign(r, name, s, subj))
    }
  }
  # an item's own columns (derive, levels): its data made under a name of
  # its own (in each condition's function, there)
  if (is.null(cond) && length(.item_steps(r))) {
    nm <- make.unique(c(avoid, paste0(name, "_data")), sep = "_")[length(avoid) + 1L]
    avoid <- c(avoid, nm)
    pre <- .make_code(nm, dname, .item_steps(r))
    dname <- nm
  }
  if (type != "ard") name <- given
  lines <- if (.item_by_code(r)) {
    # a value or a model its code makes: the expression under its name
    .item_code_lines(r, dname, name,
                     if (is.na(r$population_id)) "NULL" else paste0("pop_", .r_name(r$population_id)))
  } else if (type == "model") {
    # a model: its call under its own name, not an ARD's
    .ard_model_lines(r, dname, name, from = !is.na(.item_cell(r, "from")))
  } else if (!is.null(cond)) {
    # condition rows: the analysis once in each (purrr::pmap); a param
    # in the call's arguments or its post steps the function's argument
    rp <- r
    for (k in intersect(c("args", "post"), names(rp))) {
      if (!is.na(rp[[k]])) rp[[k]] <- .item_param_refs(rp[[k]], .item_params(r))
    }
    .ard_cond_lines(r, cond, .ard_item_calls(x, rp, keys, subj, "data", "ard"), dname, name)
  } else if (length(kids)) {
    .ard_wrapper_lines(x, r, a[kids, , drop = FALSE], keys, subj, dname, name)
  } else if (length(.split_bar(r$groups %||% NA))) {
    # condition-defined groups: the analysis once in each level
    .ard_groups_lines(x, r, .ard_analysis_lines(x, r, keys, subj, "data", "ard"), dname, name)
  } else {
    .ard_item_calls(x, r, keys, subj, dname, name, per_cols = TRUE)
  }
  list(lines = c(once$pre, pre, lines, .item_per_level_lines(r, name), once$post), name = name, avoid = avoid)
}

# An item's type, what it makes: "ard" (the default), "model" or "value".
# The program binds the items that make an ARD into the object `ard`, and
# that object, by its name, is what joins the study ARD (canon 11-29)
.item_type <- function(r) {
  t <- .item_cell(r, "type")
  if (is.na(t)) "ard" else t
}

# A value or a model item made by its `code` (`code: !r <expr>`, no
# method): the expression is the object (with `method: custom` it stops,
# .ard_spec_problems())
.item_by_code <- function(r) {
  .item_type(r) %in% c("value", "model") && !is.na(.item_cell(r, "code")) &&
    is.na(.item_cell(r, "method"))
}

# Its lines: `name <- <expr>`, the expression's `data` the item's data and
# `population` the analysis set's (as a custom analysis's code), nothing
# after it (not an ARD: not formatted, not tagged)
.item_code_lines <- function(r, data, name, pop_name) {
  c(sprintf("# %s: a %s, kept as %s (not in the ARD)", r$analysis_id, .item_type(r), name),
    .code_piece(r$code, name, "last", binds = c(data = data, population = pop_name)))
}

# The item's params: its condition rows' columns
.item_params <- function(r) .split_bar(.item_cell(r, "params"))

# An item's condition rows: a data frame of its params, or NULL
.item_conditions <- function(r) {
  cd <- r$conditions
  if (is.null(cd) || !is.list(cd)) return(NULL)
  cd <- cd[[1L]]
  if (is.null(cd) || !NROW(cd)) return(NULL)
  as.data.frame(cd, stringsAsFactors = FALSE)
}

# levels: `VAR = c("a", "b") | ...`, each a factor() of the variable.  A
# param's value there is the function's argument (.env$p): a column of the
# same name (tox_dir, made by the derive) is not it
.item_levels <- function(r, params = character()) {
  lv <- .split_bar(.item_cell(r, "levels"))
  vapply(lv, function(l) {
    v <- trimws(sub("=.*$", "", l))
    rhs <- trimws(sub("^[^=]*=", "", l))
    rhs <- .item_param_sub(rhs, params, paste0(".env$", params), unquote = TRUE)
    sprintf("%s = factor(%s, levels = %s)", v, v, rhs)
  }, "", USE.NAMES = FALSE)
}

# missing_row: each variable's missing values a row of their own
# (missing_level(), missing_label or "Missing")
.item_missing <- function(r) {
  if (!isTRUE(.ard_yes(.item_cell(r, "missing_row")))) return(character())
  lab <- .item_cell(r, "missing_label")
  if (is.na(lab)) lab <- "Missing"
  v <- .split_bar(r$variables %||% NA)
  # (only the rows of a group: a subject no group counts is not the table's)
  by <- .split_bar(r$by %||% NA)
  grp <- if (length(by) && !anyNA(by)) sprintf(", in_group(%s)", paste(by, collapse = ", ")) else ""
  # (a variable under one level of another, `missing_under`: the missing row
  # is of the subjects of that level only; the level as the table prints it)
  only <- vapply(v, function(x) {
    u <- .item_missing_under(r, x)
    if (is.null(u)) return("")
    sprintf(", only = level_rows(%s, %s)", u$parent, q(u$level))
  }, "")
  sprintf("%s = missing_level(%s, %s%s%s)", v, v, q(lab), grp, only)
}

# A variable's parent and level in the item's `missing_under` (text,
# `variable = parent: level`, `|` between them; plan_nest()'s form), NULL for none
.item_missing_under <- function(r, var) {
  mu <- .item_cell(r, "missing_under")
  if (is.na(mu)) return(NULL)
  for (piece in .split_bar(mu)) {
    at <- regexpr("=", piece, fixed = TRUE)
    if (at < 0L || trimws(substr(piece, 1L, at - 1L)) != var) next
    rest <- trimws(substring(piece, at + 1L))
    on <- regexpr(":", rest, fixed = TRUE)
    if (on < 0L) return(NULL)
    return(list(parent = trimws(substr(rest, 1L, on - 1L)), level = trimws(substring(rest, on + 1L))))
  }
  NULL
}


# analyses: {per: level} (a hierarchical item): each depth an analysis of
# its own, <id>_ANY, <id>_L1, <id>_L2 ...; the by counts are BIGN's, not
# the item's (one BIGN a report)
.item_per_level_lines <- function(r, name) {
  per <- .item_cell(r, "analysis_per")
  if (is.na(per) || !grepl("^level(:|$)", per)) return(character())
  v <- .split_bar(r$variables %||% NA)
  id <- r$analysis_id
  arms <- .split_bar(r$by %||% NA)
  # (`level:ANY,L1,L2`: the ids themselves, the any row's first; else the
  # item's id and _ANY, _L1, _L2 ...)
  own <- trimws(strsplit(sub("^level:?", "", per), ",", fixed = TRUE)[[1L]])
  ids <- if (length(own) == length(v) + 1L) own else
    c(paste0(id, "_ANY"), paste0(id, "_L", seq_along(v)))
  cases <- c(sprintf("variable == \"..ard_hierarchical_overall..\" ~ %s", q(ids[1L])),
             sprintf("variable == %s ~ %s", q(v), q(ids[-1L])),
             ".default = analysis_id")
  c(sprintf("# %s: each depth an analysis (%s); the by counts are BIGN's", id,
            paste(ids, collapse = ", ")),
    sprintf("%s <- %s |>", name, name),
    if (length(arms)) sprintf("  dplyr::filter(!variable %%in%% %s) |>", .lay(.c_str(arms), width = Inf)),
    "  dplyr::mutate(analysis_id = dplyr::case_when(",
    paste0("    ", cases, c(rep(",", length(cases) - 1L), "))")))
}

# analyses: {per: [cols]} (a condition row an analysis): the row's id, its
# analysis_id when the conditions give one, else the columns' values in its
# data joined by "_" (Lab: PARAMCD, tox_dir -> ALT_HIGH)
.item_row_id_lines <- function(r, cond) {
  rule <- .item_per_rule(r)
  per <- rule$cols
  own <- "analysis_id" %in% names(cond)
  if (!length(per) && !own) return(character())
  rule <- if (length(per)) {
    .item_id_given(sprintf("toupper(paste(%s, sep = \"_\"))",
                           paste(sprintf("unique(data$%s)", per), collapse = ", ")), rule$ids)
  } else q(r$analysis_id)
  # (the function's argument, .env$: inside mutate() a bare analysis_id is
  # the ARD's own column, which tag_ard() has added, one value a row)
  if (own) rule <- sprintf("if (nzchar(.env$analysis_id)) .env$analysis_id else %s", rule)
  sprintf("  ard <- dplyr::mutate(ard, analysis_id = %s)", rule)
}

# An item's analyses: {per: [cols], ids: {...}} as analysis_per keeps it:
# the columns |-joined, and `ids:VALUE=ID,...` the ids given for some
# values (not for per: level, whose ids are `level:...`)
.item_per_rule <- function(r) {
  per <- .split_bar(.item_cell(r, "analysis_per"))
  per <- setdiff(per[!grepl("^level:", per)], "level")
  ids <- per[startsWith(per, "ids:")]
  per <- setdiff(per, ids)
  given <- character()
  if (length(ids)) {
    kv <- trimws(strsplit(sub("^ids:", "", ids[1L]), ",", fixed = TRUE)[[1L]])
    kv <- kv[grepl("=", kv, fixed = TRUE)]
    given <- stats::setNames(trimws(sub("^[^=]*=", "", kv)), trimws(sub("=.*$", "", kv)))
  }
  list(cols = per, ids = given)
}

# The id rule `x` (R giving the id), the ids given for some values first
.item_id_given <- function(x, ids) {
  if (!length(ids)) return(x)
  map <- sprintf("c(%s)", paste(sprintf("%s = %s", q(names(ids)), q(unname(ids))),
                                collapse = ", "))
  sprintf("dplyr::coalesce(unname(%s[%s]), %s)", map, x, x)
}

# analyses: {per: [cols]} on an item with no condition rows (a shift
# table's <PARAMCD>, canon 2026-11-18 S4): each row of the call's ARD an
# analysis, its id the row's value of the columns -- a `by` column's
# group<j>_level, or the call's one variable's variable_level -- joined by
# "_"; the ids given for some values (analysis_ids) first
.item_per_cols_lines <- function(r, call, name) {
  rule <- .item_per_rule(r)
  if (!length(rule$cols)) return(character())
  by <- .split_bar(call$by %||% NA)
  v <- .split_bar(call$variables %||% NA)
  at <- vapply(rule$cols, function(cn) {
    j <- match(cn, by)
    if (!is.na(j)) return(sprintf("as.character(unlist(group%d_level))", j))
    if (identical(v, cn)) return("as.character(unlist(variable_level))")
    NA_character_
  }, "")
  if (anyNA(at)) {
    .ard_stop(sprintf(paste0("%s: analyses per %s, but a call of the item counts no %s ",
                             "(in its by, or as its one variable)."),
                      r$analysis_id, paste(rule$cols, collapse = ", "),
                      paste(rule$cols[is.na(at)], collapse = ", ")))
  }
  id <- if (length(at) == 1L) sprintf("toupper(%s)", at) else
    sprintf("toupper(paste(%s, sep = \"_\"))", paste(at, collapse = ", "))
  c(sprintf("# %s: an analysis a value of %s", r$analysis_id, paste(rule$cols, collapse = ", ")),
    sprintf("%s <- dplyr::mutate(%s, analysis_id = %s)", name, name,
            .item_id_given(id, rule$ids)))
}

# An item's condition rows and its calls from the sheets (conditions,
# ards): list columns `conditions` (a data frame of its params) and `ards`
# (a list of calls, each a list of cells), unless the rows hold them already
.item_attach <- function(x, a) {
  if (!nrow(a)) return(a)
  if (!is.null(a$conditions) && !is.null(a$ards)) return(a)
  # (a function of the sheets alone: kept by them, tflspec#1392 -- each
  # report's ARD program attached the study's rows again)
  .keep_pure("item_attach", list(x$conditions, x$ards, a),
             function() .item_attach_now(x, a))
}
.item_attach_now <- function(x, a) {
  if (is.null(a$conditions) && is.data.frame(x$conditions) && nrow(x$conditions)) {
    at <- .item_rows_of(x$conditions, a$output_id, a$analysis_id)
    a$conditions <- I(lapply(seq_len(nrow(a)), function(i)
      .item_cond_rows(x$conditions, a$output_id[i], a$analysis_id[i], .item_params(a[i, ]),
                      rows = if (!is.null(at)) at[[i]])))
  }
  if (is.null(a$ards) && is.data.frame(x$ards) && nrow(x$ards)) {
    at <- .item_rows_of(x$ards, a$output_id, a$analysis_id)
    a$ards <- I(lapply(seq_len(nrow(a)), function(i)
      .item_ards_rows(x$ards, a$output_id[i], a$analysis_id[i], rows = if (!is.null(at)) at[[i]])))
  }
  a
}

# The columns of its data a template item reads beyond its by, strata and
# variables: its calls' (ards:), its conditions' `where`, its row_where and
# its derive's; not its params, not the columns its derive makes (those:
# attribute "made")
.item_reads <- function(r, d = NULL) {
  p <- .item_params(r)
  cd <- .item_conditions(r)
  # (condition rows with a data of their own, SR0944: on `d`, those rows
  # only; the item's calls read the item's own data)
  if (!is.null(d) && !is.null(cd) && "data" %in% names(cd)) {
    rd <- .cond_row_data(cd, .data_col(r))
    cd <- cd[rd == d, , drop = FALSE]
    if (!identical(d, .data_col(r))) {
      ex <- if ("where" %in% names(cd)) as.character(unlist(cd$where)) else character()
      cols <- unlist(lapply(ex[!is.na(ex) & nzchar(trimws(ex))], .expr_cols))
      return(structure(setdiff(unique(as.character(cols)), c(p, "")), made = character()))
    }
  }
  der <- .split_bar(.item_cell(r, "derive"))
  made <- trimws(sub("=.*$", "", der))
  ar <- .item_ards(r)
  cols <- unlist(lapply(ar, function(e) unlist(lapply(e[intersect(c("by", "strata", "variables"), names(e))], .split_bar))))
  ex <- c(if (!is.null(cd) && "where" %in% names(cd)) as.character(unlist(cd$where)),
          .item_cell(r, "row_where"), sub("^[^=]*=", "", der))
  cols <- c(cols, unlist(lapply(ex[!is.na(ex)], .expr_cols)))
  # (a column the derive remakes from itself is read too)
  made <- setdiff(made, unlist(lapply(sub("^[^=]*=", "", der), .expr_cols)))
  structure(setdiff(unique(as.character(cols)), c(p, made, "")), made = as.character(made))
}

# The names an R expression reads as columns (its symbols, not a function's
# name, a package's, an argument's or the name after `$`)
.expr_cols <- function(txt) {
  pd <- tryCatch(utils::getParseData(parse(text = txt, keep.source = TRUE)),
                 error = function(e) NULL)
  if (is.null(pd) || !nrow(pd)) return(character())
  pd <- pd[pd$terminal, , drop = FALSE]
  pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
  after <- c("", utils::head(pd$token, -1L))
  unique(pd$text[pd$token == "SYMBOL" & !after %in% c("'$'", "'@'")])
}

# An item's calls (ards:): a list, each a list of its cells; NULL for none
.item_ards <- function(r) {
  ar <- r$ards
  if (is.null(ar) || !is.list(ar)) return(NULL)
  ar <- ar[[1L]]
  if (is.null(ar) || !length(ar)) return(NULL)
  lapply(ar, function(e) lapply(e, .sheet_cell))
}

# The overall of an item of calls (ards:) with `overall`: each call that
# has a variable of the item's own by again, without the item's by (its
# groups: the Total column), the call's other by kept -- a shift table's
# cells by group, parameter and category after baseline become the cells
# by parameter and category.  The same rule as an item of one call, whose
# by is the item's: the call without its by (.ard_analysis_call()).  A
# list of calls as .item_ards() gives them; none without `overall`.
.item_overall_calls <- function(r, ar) {
  grp <- .split_bar(r$by %||% NA)
  if (!isTRUE(.ard_yes(r$overall %||% NA)) || !length(grp)) return(list())
  out <- lapply(ar, function(e) {
    # (a call without a by of its own has the item's)
    b <- .split_bar(if ("by" %in% names(e)) e$by else r$by)
    if (!any(b %in% grp)) return(NULL)
    keep <- setdiff(b, grp)
    e$by <- if (length(keep)) paste(keep, collapse = " | ") else NA_character_
    e
  })
  Filter(Negate(is.null), out)
}

# An item's call, or its calls (ards:): each the item with the call's keys
# over its own, under a name of its own, bound into the item's (one
# analysis_id); in a condition row's function, into its `ard`
.ard_item_calls <- function(x, r, keys, subj, data, name, per_cols = FALSE) {
  ar <- .item_ards(r)
  if (is.null(ar)) {
    return(c(.ard_analysis_lines(x, r, keys, subj, data, name),
             if (per_cols) .item_per_cols_lines(r, r, name)))
  }
  # overall: each call again without the item's own by, its other by kept
  # (.item_overall_calls()); a call says its by itself, so no call repeats
  # itself without all of it
  ov <- .item_overall_calls(r, ar)
  ar <- c(ar, ov)
  total <- c(rep(FALSE, length(ar) - length(ov)), rep(TRUE, length(ov)))
  nm <- paste0(if (identical(name, "ard")) ".ard" else name, "_", seq_along(ar))
  out <- character()
  for (k in seq_along(ar)) {
    rk <- r
    for (key in names(ar[[k]])) rk[[key]] <- ar[[k]][[key]]
    rk$overall <- NA_character_
    if (total[k]) rk$shown_by <- r$by
    # (a shift table's corner with each parameter's own denominator: a
    # value at a time, R/ard_corner.R)
    sl <- .item_corner_sliced(x, r, rk)
    one <- if (is.null(sl)) .ard_analysis_lines(x, rk, keys, subj, data, nm[k]) else
      .item_corner_lines(.ard_analysis_lines(x, rk, keys, subj, ".d", ".a"), sl, data, nm[k],
                         r$analysis_id)
    out <- c(out,
             if (total[k]) sprintf("# %s: the Total column, a call again without %s",
                                   r$analysis_id, paste(.split_bar(r$by), collapse = ", ")),
             one,
             if (per_cols) .item_per_cols_lines(r, rk, nm[k]))
  }
  c(out, sprintf("# %s: its %d calls, one analysis", r$analysis_id, length(ar)),
    sprintf("%s <- bind_items(%s)", name, paste(nm, collapse = ", ")))
}

# A model item (type: model): its call under its own name, not bound into
# the ARD; the call's `data` the item's data
.ard_model_lines <- function(r, data, name, from = FALSE) {
  args <- .item_cell(r, "args")
  args <- if (is.na(args)) character() else trimws(args)
  if (from) {
    # `name <- from |> method(args)`: the pipe fills the first argument
    return(c(sprintf("# %s: a model, kept as %s (not in the ARD)", r$analysis_id, name),
             .pipe_code(name, data, list(sprintf("%s(%s)", r$method, paste(args, collapse = ", "))))))
  }
  if (!length(args) || !grepl("\\bdata\\s*=", args)) {
    args <- paste(c(args, paste0("data = ", data)), collapse = ", ")
  } else {
    args <- gsub("\\bdata\\s*=\\s*data\\b", paste0("data = ", data), args)
  }
  c(sprintf("# %s: a model, kept as %s (not in the ARD)", r$analysis_id, name),
    sprintf("%s <- %s(%s)", name, r$method, args))
}

# Each `{p}` (and `"{p}"` with `unquote`) of the item's params in `x`
# put as `to[p]`: the one place that fills an item's params.  The ARD
# program puts the param's name (the one-row function's argument), the
# review the row's value (.items_by_row()).
.item_param_sub <- function(x, params, to = params, unquote = FALSE) {
  for (k in seq_along(params)) {
    if (unquote) x <- gsub(paste0("\"{", params[k], "}\""), to[k], x, fixed = TRUE)
    x <- gsub(paste0("{", params[k], "}"), to[k], x, fixed = TRUE)
  }
  x
}

# `"{p}"` and `{p}` of an item's param p: the one-row function's argument p
.item_param_refs <- function(x, params) .item_param_sub(x, params, unquote = TRUE)

# The item once in each of its condition rows, every {param} of its text
# filled with the row's value (a blank `where` is TRUE): what the ARD
# program runs, as the review reads it.  `a`: the analyses of `x` (a
# spec's sheets).  An item without params stays one row.  The columns
# `cond_row` (the row, said as the user finds it: NA for no row) and
# `filled` (the columns whose text the row changed, `|` between) tell
# which row a finding is about.
.items_by_row <- function(x, a = x$analyses) {
  a <- .item_attach(x, a)
  n <- nrow(a)
  a$cond_row <- rep(NA_character_, n)
  a$filled <- rep(NA_character_, n)
  if (is.null(a$conditions) || !n) return(a)
  cds <- lapply(seq_len(n), function(i) if (length(.item_params(a[i, ]))) .item_conditions(a[i, ]))
  reps <- vapply(cds, function(cd) if (is.null(cd)) 1L else nrow(cd), 1L)
  src <- rep(seq_len(n), reps)
  out <- a[src, , drop = FALSE]
  skip <- c("output_id", "analysis_id", "parent", "cond_row", "filled", "params")
  at <- 0L
  for (i in seq_len(n)) {
    for (k in seq_len(reps[i])) {
      at <- at + 1L
      if (is.null(cds[[i]])) next
      p <- .item_params(a[i, ])
      val <- vapply(p, function(q) {
        v <- if (q %in% names(cds[[i]])) trimws(as.character(cds[[i]][[q]][k])) else NA_character_
        if (!is.na(v) && nzchar(v)) return(v)
        if (q == "where") "TRUE" else ""
      }, "")
      changed <- character()
      for (cn in setdiff(names(out), skip)) {
        v <- out[[cn]][at]
        if (!is.character(v) || is.na(v)) next
        f <- .item_param_sub(v, p, val)
        if (!identical(f, v)) changed <- c(changed, cn)
        out[[cn]][at] <- f
      }
      # (the `where` param is the row's condition on the item's data, with
      # or without a `where` of the item naming it: the item's own where,
      # if it is more than `{where}`, comes after it, as the program filters)
      if ("where" %in% p && "where" %in% names(out)) {
        own <- out$where[at]
        if (!is.na(a$where[i]) && trimws(a$where[i]) == "{where}") own <- NA_character_
        row_where <- if (val[["where"]] == "TRUE") NA_character_ else val[["where"]]
        w <- c(row_where, own)
        w <- w[!is.na(w)]
        out$where[at] <- if (!length(w)) NA_character_ else if (length(w) == 1L) w else
          paste0("(", w, ")", collapse = " & ")
        changed <- c(changed, "where")
      }
      # (a row that runs on a data of its own, SR0944)
      if ("data" %in% names(cds[[i]]) && !is.na(cds[[i]]$data[k]) && nzchar(trimws(cds[[i]]$data[k]))) {
        out$data[at] <- trimws(cds[[i]]$data[k])
        changed <- c(changed, "data")
      }
      shown <- val[setdiff(names(val), "where")]
      shown <- shown[nzchar(shown)]
      out$cond_row[at] <- sprintf("conditions row %d%s", k, if (length(shown))
        paste0(": ", paste(names(shown), shown, collapse = ", ")) else "")
      out$filled[at] <- paste(unique(changed), collapse = "|")
    }
  }
  rownames(out) <- NULL
  out
}

# The steps an item's own columns make: dplyr::mutate() of its derive,
# its levels and (a stratified Wilson row) its stratum as a factor
.item_steps <- function(r, params = character()) {
  d <- c(.item_param_refs(.split_bar(.item_cell(r, "derive")), params),
         .item_levels(r, params), .item_missing(r), .item_strat_factor(r))
  if (!length(d)) return(character())
  sprintf("dplyr::mutate(%s)", paste(d, collapse = ", "))
}

# An item's `where` that reads its params: not the item's data's condition
# but each condition row's (.ard_cond_lines()).  `{where}`, the where
# param itself, goes; another (PARAM == "{param}") is kept as `row_where`.
.item_param_where <- function(a) {
  if (is.null(a$params) || is.null(a$where)) return(a)
  if (is.null(a$row_where)) a$row_where <- rep(NA_character_, nrow(a))
  for (i in seq_len(nrow(a))) {
    w <- trimws(a$where[i])
    p <- .item_params(a[i, ])
    if (is.na(w) || !length(p)) next
    if (grepl("^[{][A-Za-z0-9_.]+[}]$", w) && gsub("[{}]", "", w) %in% p) {
      a$where[i] <- NA_character_
    } else if (any(vapply(p, function(q) grepl(paste0("{", q, "}"), w, fixed = TRUE), TRUE))) {
      a$row_where[i] <- w
      a$where[i] <- NA_character_
    }
  }
  a
}

# BIGN with no variable (a template's `by` left empty): the analysis set's
# N, total_n
.item_bign <- function(a) {
  if (is.null(a$analysis_id) || is.null(a$method)) return(a)
  v <- a$variables %||% rep(NA_character_, nrow(a))
  hit <- a$analysis_id %in% "BIGN" & vapply(v, function(x) !length(.split_bar(x)), TRUE)
  a$method[hit] <- "total_n"
  a
}

# An item with condition rows: a tribble of them, a function of one row
# (its params) making the item's data and its ARD, and purrr::pmap().  A
# `where` param is the row's condition (blank: TRUE); the item's derive
# reads the params as the function's arguments.  A `data` column (SR0944):
# each row's data (the item's for a blank one), the function's argument
# `data`, the tribble's cell the data itself.
.ard_cond_lines <- function(r, cond, inner, data, name) {
  p <- .item_params(r)
  if (!length(p)) p <- names(cond)
  # (an analysis_id column: the row's own id, else the per rule's)
  if ("analysis_id" %in% names(cond)) {
    cond$analysis_id[is.na(cond$analysis_id)] <- ""
    p <- unique(c(p, "analysis_id"))
  }
  own_data <- "data" %in% names(cond)
  if (own_data) {
    cond$data <- .cond_row_data(cond, data)
    p <- unique(c(p, "data"))
  }
  tab <- paste0(name, "_conditions")
  fun <- paste0(name, "_one")
  rows <- vapply(seq_len(nrow(cond)), function(k) {
    f <- vapply(p, function(col) {
      v <- if (col %in% names(cond)) as.character(unlist(cond[[col]][k])) else NA_character_
      blank <- !length(v) || is.na(v[1L]) || !nzchar(trimws(v[1L]))
      # (a where the R condition itself, quote()d; blank: every record)
      if (col == "where") return(if (blank) "quote(TRUE)" else sprintf("quote(%s)", trimws(v[1L])))
      # (a row's data: the data itself, by its name)
      if (col == "data") return(trimws(v[1L]))
      q(if (blank) "" else v[1L])
    }, "")
    one <- paste0("  ", paste(f, collapse = ", "), ",")
    if (nchar(one) > 100L) paste0("  ", f, ",", collapse = "\n") else one
  }, "")
  rows[length(rows)] <- sub(",$", "", rows[length(rows)])
  rw <- .item_cell(r, "row_where")
  steps <- c(if ("where" %in% p) "dplyr::filter(!!where)",
             if (!is.na(rw)) sprintf("dplyr::filter(%s)", .item_param_refs(rw, p)),
             .item_steps(r, p))
  from <- if (own_data) "data" else data
  make <- if (length(steps)) {
    c(sprintf("  data <- %s |>", from),
      paste0("    ", steps, c(rep(" |>", length(steps) - 1L), "")))
  } else if (!own_data) sprintf("  data <- %s", data)
  inner <- unlist(strsplit(inner, "\n", fixed = TRUE))
  # (a model of a subgroup: its reference arm must have a record in it,
  # else no estimate; see ard_regression_checked() in the study helpers)
  if (identical(r$method, "regression")) {
    row <- paste(sprintf("%s = %s", setdiff(p, c("where", "data")), setdiff(p, c("where", "data"))), collapse = ", ")
    inner <- sub("ard_regression_checked(", sprintf("ard_regression_checked(.row = c(%s), %s", row, if (own_data) "" else paste0(".all = ", from, ", ")), inner, fixed = TRUE)
  }
  c(sprintf("# %s: in each condition row (%s)", r$analysis_id, paste(p, collapse = ", ")),
    sprintf("%s <- dplyr::tribble(", tab),
    paste0("  ", paste0("~", p, collapse = ", "), ","),
    rows,
    ")",
    sprintf("%s <- function(%s) {", fun, paste(p, collapse = ", ")),
    make,
    paste0("  ", inner),
    .item_row_id_lines(r, cond),
    "  ard",
    "}",
    sprintf("%s <- purrr::pmap(%s, %s) |>", name, tab, fun),
    "  dplyr::bind_rows()")
}
