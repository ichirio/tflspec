# ============================================================================
#  The texts of a SPEC that a function turns into code (spec 5-11-18)
# ----------------------------------------------------------------------------
#  A text is not always only a text.  stat_summary(fun = "median") looks the
#  function up by its name, facet_wrap("AVISIT") parses it, and a glue text
#  runs what stands in its braces, `{...}` -- also a text that only ends up in
#  a message of the package.  tfl_spec_r_exprs() gives these as rows of the
#  kind `text`: the code as it would run, with its place.  It judges nothing.
#
#  inst/spec/text_code.csv is the list, one row a function (`fn`, `*` at its
#  end for a family) and argument (`arg`; `method.args$family` an entry of a
#  list passed on, `method.args$*` any), with its `kind`:
#
#    name   a function's name, looked up and called: "median" is median()
#    model  the same, of a model: the function gets its formula and the data
#           from the arguments beside it (geom_smooth(method = "lm"))
#    code   parsed as R and evaluated: a facet's "AVISIT", "~ AVISIT"
#    glue   what stands in the braces is evaluated
#    message  a text a package puts into its messages, whose braces are
#           evaluated: one put together with braces is not known beforehand
#    bare   a function written bare (labels: percent), as in a slot `name`; a
#           quoted text stays a text there
#    r      R itself, pasted into the program: a card's `code` (its rows are
#           R's own, .r_exprs_card_leaves())
#    column, number  an argument of a card of tflspec's own that its writer
#           puts into the program as it is: the name of a column, of a data or
#           of an object (of a map, its names); a number (.r_exprs_card_rows())
#    none   looked at: a word of the function's own
#
#  `plain`: the words, `|` between them, that the argument takes and that are
#  no function (method: auto).
#  R completes a shortened argument name (form = is formula =): so does the
#  reader, by the function's own arguments, and in a list passed on by the
#  beginning of a name.
#
#  One rule for `name`, `code` and `glue`: the text is written out there, or
#  the value is known to be no text; anything else -- a name, a text behind
#  any other call -- is known only when the program runs.
#
#  A function that itself has a row `name`, `model`, `code` or `glue` (lm, glm,
#  coxph, ard_regression) is no value: given to another function it would take
#  a text from the data for its formula (across(W, lm)).  It is called, its
#  formula written out, function(x) lm(y ~ x); only a slot `model` takes it.
#
#  Braces are looked for in every text and every name of a report, not only in the arguments
#  of kind `glue`: cards puts a column's name in its messages, which cli
#  evaluates.  The rows `glue` are the arguments whose text must be readable
#  beforehand: one put together when the program runs (paste0(...)) is a row
#  with an `error`, as it is for `name` and `code`.
#
#  test-spec-r-exprs-text.R runs a harmless trace through every row, and
#  through the arguments of the figure and ARD functions with no row.
# ============================================================================

.text_code_store <- new.env(parent = emptyenv())

.text_code_table <- function() {
  if (is.null(.text_code_store$rows)) {
    .text_code_store$rows <- .csv_read(system.file("spec", "text_code.csv", package = "tflspec", mustWork = TRUE),
                                       colClasses = "character", na.strings = "")
  }
  .text_code_store$rows
}

# The arguments of a function that take code as a text: the rows of the table,
# the function's own before its family's.  By its name alone (`pkg::` aside)
.text_code_args <- function(fn) {
  t <- .text_code_table()
  fam <- endsWith(t$fn, "*")
  hit <- t$fn == fn | (fam & startsWith(fn, sub("[*]$", "", t$fn)))
  t <- t[hit, , drop = FALSE][order(fam[hit]), , drop = FALSE]
  t[!duplicated(t$arg), , drop = FALSE]
}

# The row for the argument `nm`, or NULL: its own, else any (`*`).  Of an entry
# of the list argument `under`, also the one it is the beginning of
.text_code_arg <- function(t, nm, under = NULL) {
  if (is.null(under)) {
    t <- t[!grepl("$", t$arg, fixed = TRUE), , drop = FALSE]
  } else {
    t <- t[startsWith(t$arg, paste0(under, "$")), , drop = FALSE]
    t$arg <- substring(t$arg, nchar(under) + 2L)
  }
  hit <- which(t$arg == nm)
  if (!length(hit) && nzchar(nm) && !is.null(under)) hit <- which(startsWith(t$arg, nm))
  if (!length(hit)) hit <- which(t$arg == "*")
  if (!length(hit) || t$kind[hit[1L]] %in% c("none", "r", "column", "number")) return(NULL)
  list(kind = t$kind[hit[1L]], plain = t$plain[hit[1L]])
}

# base's functions that make a text of others: what they give is not known
# before the program runs
.text_makers <- c("paste", "paste0", "sprintf", "format", "sub", "gsub", "substr", "substring", "tolower", "toupper",
                  "trimws", "as.character", "rev", "strrep", "chartr", "casefold", "formatC", "toString", "sQuote",
                  "dQuote", "encodeString", "glue", "str_glue", "str_c", "str_replace", "str_replace_all")

# The name of the function a call calls (`pkg::` aside), "" when it is none
.text_head <- function(e) {
  h <- if (is.call(e)) e[[1L]]
  if (is.name(h)) return(as.character(h))
  if (is.call(h) && is.name(h[[1L]]) && as.character(h[[1L]]) %in% c("::", ":::")) return(as.character(h[[3L]]))
  ""
}

# A function's name in a text as the call of it: "median" is median(),
# "stats::sd" stats::sd().  A text that is no name is not found by R either,
# but is shown as the code it holds.
.text_name_call <- function(s, package = NA_character_) {
  re <- "^(?:([A-Za-z][A-Za-z0-9.]*):::?)?([A-Za-z.][A-Za-z0-9._]*)$"
  m <- regmatches(s, regexec(re, trimws(s), perl = TRUE))[[1L]]
  if (!length(m)) return(.text_parse(s))
  pk <- if (nzchar(m[2L])) m[2L] else package
  f <- as.name(m[3L])
  list(expr = list(as.call(list(if (is.na(pk) || pk %in% "base") f else call("::", as.name(pk), f)))))
}

.text_parse <- function(s) {
  tryCatch(list(expr = as.list(parse(text = s, keep.source = FALSE))),
           error = function(e) list(error = .r_parse_message(conditionMessage(e), s)))
}

# The code in a text's braces: every `{...}` that reads as R and calls
# something.  Each opening brace with each closing one after it, as a brace in
# a quoted text (`{f("}")}`) does not end the code.
.text_braces <- function(s) {
  if (is.na(s) || !grepl("[{].*[(].*[}]", s)) return(list())
  ch <- strsplit(s, "", fixed = TRUE)[[1L]]
  out <- list()
  for (i in which(ch == "{")) {
    for (j in which(ch == "}")) {
      if (j < i + 3L) next
      e <- tryCatch(parse(text = paste(ch[(i + 1L):(j - 1L)], collapse = ""), keep.source = FALSE), error = function(e) NULL)
      if (any(vapply(as.list(e), .text_calls_any, NA))) out <- c(out, as.list(e))
    }
  }
  unique(out)
}

# Whether an expression calls anything: the tokens of a SPEC's own texts do
# not, `{n}`, `{{col}}`, one with a format (`{N:d}`, which R reads as `N:d`;
# `{mean:.1f}` does not read) or a value (`{n:Placebo}`)
.text_calls_any <- function(e) {
  if (!is.call(e)) return(FALSE)
  !.text_head(e) %in% c("{", "(", ":") || any(vapply(as.list(e)[-1L], .text_calls_any, NA))
}

# A text made when the program runs that may hold braces: a piece of it opens
# or closes one the piece alone does not, or is changed in its braces
.text_makes_braces <- function(e) {
  if (!.text_head(e) %in% .text_makers) return(FALSE)
  s <- unlist(lapply(as.list(e)[-1L], function(a) if (!missing(a) && is.character(a)) a))
  s <- s[!is.na(s) & grepl("[{}]", s)]
  if (!length(s)) return(FALSE)
  if (!.text_head(e) %in% c("paste", "paste0", "format", "as.character")) return(any(grepl("{", s, fixed = TRUE)))
  any(nchar(gsub("[^{]", "", s)) != nchar(gsub("[^}]", "", s)))
}

# The function a call calls, where it is installed (one of the study's helpers
# too), or NULL
.text_call_fun <- function(e) {
  h <- e[[1L]]
  nm <- .text_head(e)
  if (!nzchar(nm)) return(NULL)
  if (!is.call(h)) {
    f <- get0(nm, envir = .helpers_env(), mode = "function", inherits = FALSE)
    if (is.function(f)) return(f)
  }
  pk <- if (is.call(h)) as.character(h[[2L]]) else c("ggplot2", "scales", "dplyr", "cards", "cardx", "ggsurvfit", "ggh4x", "stats", "survival", "MASS",
                                                    "geepack", "mmrm", "nlme", "lme4", "mgcv", "quantreg", "purrr", "base")
  for (p in pk) {
    f <- tryCatch(getExportedValue(p, nm), error = function(err) NULL)
    if (is.function(f)) return(f)
  }
  NULL
}

# The arguments that take a function, by their usual names, and those that
# take a list of what is handed on to it
.text_fn_args <- c(".f", "f", "fn", ".fn", ".fns", "fun", "FUN", "what", "fun.data", "fun.min", "fun.max", "tidy_fun")
.text_handed_args <- c("args", ".args", "fun.args", "MoreArgs", "method.args")

# The functions a value names: `stats::lm`, lm, "lm", each of a list of them;
# as the heads of calls
.text_named_fns <- function(v) {
  if (is.character(v)) v <- if (length(v) == 1L) tryCatch(str2lang(v), error = function(e) NULL)
  if (is.name(v) || .text_head(v) %in% c("::", ":::")) return(list(v))
  if (is.call(v) && .text_head(v) %in% c("list", "c", "(", "{", "if", "ifelse")) {
    return(unlist(lapply(as.list(v)[-1L], function(x) if (!missing(x)) .text_named_fns(x)), recursive = FALSE))
  }
  list()
}

# The calls a call hands its arguments on to: of `ard_strata(d, .f = ard_x,
# method = "lm")` ard_x(<the data>, method = "lm").  `called`: its arguments'
# names (.text_arg_names()).  Every other named argument goes with it, one by
# position when it goes into `...` (or its place is not known), and the
# entries of a list handed on.  Attribute `untold`: a list handed on
# that is not written out, to a function with a row in the list
.text_handed_on <- function(e, called) {
  a <- as.list(e)[-1L]
  is <- function(i, of) !missing(i) && any(called[[i]] %in% of)
  at <- seq_along(a)[!vapply(a, function(x) identical(x, quote(expr = )), NA)]
  fn_at <- at[vapply(at, is, NA, of = .text_fn_args)]
  out <- list()
  untold <- list()
  for (i in fn_at) for (f in .text_named_fns(a[[i]])) {
    rows <- nrow(.text_code_args(.text_head(as.call(list(f))))) > 0L
    rest <- list()
    for (j in setdiff(at, fn_at)) {
      v <- a[[j]]
      if (is(j, .text_handed_args)) {
        if (.text_head(v) %in% c("list", "c", "alist")) rest <- c(rest, as.list(v)[-1L]) else
          if (rows && !is.null(v)) untold <- c(untold, list(v))
        next
      }
      n <- names(a)[j] %||% ""
      if (nzchar(n) || is.null(called[[j]]) || any(!nzchar(called[[j]]))) rest <- c(rest, a[j])
    }
    # (what the call itself gives it first: nothing (do.call()), the data, or two
    # (map2()); one by position is read at each of these shifts)
    lead <- if (!all(nzchar(names(rest) %||% rep("", length(rest))))) 0:2 else as.integer(!.text_head(e) %in% c("do.call", "exec", "partial"))
    for (n in lead) out <- c(out, list(as.call(c(list(f), rep(list(quote(.text_first)), n), rest))))
  }
  structure(out, untold = untold)
}

# The functions whose formals may name the arguments of the call `e` of `f`: `f`
# and, of a generic, its methods (which one runs hangs on its first argument)
.text_call_methods <- function(e, f) {
  if (is.null(f)) return(list())
  m <- lapply(c("data.frame", "default", "formula"), function(cl) {
    tryCatch(utils::getS3method(.text_head(e), cl, envir = environment(f) %||% baseenv()), error = function(err) NULL)
  })
  c(list(f), Filter(is.function, m))
}

# The names the arguments of the call `e` may have, one character vector an
# argument: as written (a shortened one completed, as R does), or by position
# as each of `fns` names it ("": it goes into `...`); NULL for one whose place cannot be named.  An empty argument
# (`lm("y ~ x", d, )`) keeps its place
.text_arg_names <- function(e, fns) {
  a <- as.list(e)[-1L]
  written <- names(a) %||% rep("", length(a))
  if (!length(fns)) return(lapply(written, function(w) if (nzchar(w)) w))
  mark <- paste0(".text_arg_", seq_along(a))
  marked <- as.call(c(list(e[[1L]]), stats::setNames(lapply(mark, as.name), written)))
  by <- lapply(fns, function(f) {
    m <- tryCatch(as.list(match.call(f, marked, expand.dots = TRUE))[-1L], error = function(err) NULL)
    if (is.null(m)) return(NULL)
    (names(m) %||% rep("", length(m)))[match(mark, vapply(m, function(x) as.character(x)[1L], ""))]
  })
  by <- Filter(Negate(is.null), by)
  lapply(seq_along(a), function(i) {
    n <- unique(vapply(by, `[`, "", i))
    if (nzchar(written[i])) unique(c(n[!is.na(n) & nzchar(n)], if (!length(by) || !all(nzchar(n))) written[i])) else if (length(by)) n
  })
}

# Whether a function's name in a text is one of `own` (`pkg::name`)
.text_is_own <- function(s, own) {
  s <- trimws(s)
  s %in% own || (!grepl("::", s, fixed = TRUE) && s %in% sub("^.*::", "", own))
}

# Whether the value `v` is, by its name, a function that reads a text as code:
# one with a row of its own of these kinds (a family's row, ard_*, does not count)
.text_reads_code <- function(v) {
  if (!is.name(v) && !.text_head(v) %in% c("::", ":::")) return(FALSE)
  t <- .text_code_table()
  any(t$fn == .text_head(as.call(list(v))) & t$kind %in% c("name", "model", "code", "glue"))
}
.text_reads_code_words <- paste("a function that reads a text as code is given as a value: write it as",
                                "function(x) ... with the formula written out")

# The rows of one expression: list(at, text, expr | error), `at` the
# arguments' names down to the text; `name` TRUE for a function's name.  `made`: the names the report gives a
# value itself (its objects, an assignment): one in a function's place may
# hold a text.
.text_code_scan <- function(e, made = character()) {
  out <- list()
  seen <- character()
  add <- function(at, text, r) {
    # (met twice: as the call's own argument and as one handed on)
    key <- paste(c(at, text, r$error, vapply(r$expr, .fig_deparse, "")), collapse = "\r")
    if (key %in% seen) return(invisible())
    seen <<- c(seen, key)
    out[[length(out) + 1L]] <<- c(list(at = at, text = text), r)
    invisible()
  }
  run_time <- function(at, e, what) {
    add(at, .fig_deparse(e), list(error = sprintf("%s: it is known only when the program runs", what)))
  }
  # a value in an argument of a kind
  slot <- function(v, row, at, package) {
    if (missing(v) || is.null(v) || is.null(row)) return(invisible())
    kind <- row$kind
    model <- kind == "model"
    if (model) kind <- "name"
    # (written bare: walk() says it)
    if (!model && .text_reads_code(v)) return(invisible())
    if (is.character(v)) {
      for (s in setdiff(v, c(NA, strsplit(row$plain %||% "", "|", fixed = TRUE)[[1L]]))) {
        if (kind == "name" && !model && length(f <- .text_named_fns(s)) && .text_reads_code(f[[1L]])) {
          add(at, s, list(error = .text_reads_code_words))
        } else if (kind == "name") add(at, s, c(.text_name_call(s, package), list(name = TRUE)))
        if (kind == "code") {
          r <- .text_parse(s)
          # (its names are columns)
          if (length(r$expr)) r$expr <- lapply(r$expr, function(x) call("vars", x))
          add(at, s, r)
        }
      }
      return(invisible())
    }
    # (a function written bare; a name the report gives a value itself may
    # hold a text)
    if (is.name(v) || .text_head(v) %in% c("::", ":::")) {
      if (.fig_deparse(v) %in% c("T", "F")) return(invisible())
      if (kind %in% c("code", "glue")) {
        run_time(at, v, "a name where a text is read as code")
      } else if (is.name(v) && as.character(v) %in% made) {
        if (kind == "name") run_time(at, v, "a value of the report's own in a function's place")
      } else if (kind %in% c("name", "bare")) {
        add(at, .fig_deparse(v), c(.text_name_call(.fig_deparse(v)), list(name = TRUE)))
      }
      return(invisible())
    }
    if (!is.call(v)) return(invisible())
    h <- .text_head(v)
    if (h %in% c("c", "list", "if", "ifelse", "(", "{", "alist")) {
      a <- as.list(v)[-1L]
      for (i in seq_along(a)) if (!(h %in% c("if", "ifelse") && i == 1L)) slot(a[[i]], row, at, package)
    } else if (switch(kind, bare = FALSE, name = !.text_gives_fn(h), code = !.text_gives_formula(h), glue = TRUE, h %in% .text_makers)) {
      run_time(at, v, "a text made by a call")
    }
    invisible()
  }
  # the entries of a list in an argument, each by its name
  # (`model`: the model it is handed to, when the call names one: its own rows
  # say more than the family's -- mmrm's `method` is a word, lm's a function)
  entries <- function(v, t, under, at, model = NULL) {
    if (!is.call(v) || !.text_head(v) %in% c("list", "c", "alist", "data.frame", "tribble", "tibble")) {
      rows <- t[startsWith(t$arg, paste0(under, "$")), , drop = FALSE]
      return(slot(v, list(kind = if ("name" %in% rows$kind) "name" else rows$kind[1L], plain = NA_character_), at, NA_character_))
    }
    w <- as.list(v)[-1L]
    # (tribble(~a, ~b, 1, 2): its columns by their heads)
    if (.text_head(v) == "tribble") {
      head <- vapply(w, function(x) .text_head(x) == "~" && length(x) == 2L, NA)
      names(w) <- rep(vapply(w[head], function(x) as.character(x[[2L]])[1L], ""), length.out = length(w))
      w <- w[!head]
    }
    nm <- names(w) %||% rep("", length(w))
    mine <- if (!is.null(model)) .text_code_args(model)
    for (i in seq_along(w)) {
      row <- if (nzchar(nm[i]) && nm[i] %in% mine$arg) .text_code_arg(mine, nm[i]) else .text_code_arg(t, nm[i], under)
      slot(w[[i]], row, c(at, if (nzchar(nm[i])) nm[i]), NA_character_)
    }
  }
  braces <- function(s, at) {
    for (x in s) for (b in .text_braces(x)) add(at, x, list(expr = list(b)))
    invisible()
  }
  # a function that reads a text as code, as the value `v`
  as_value <- function(v, at) {
    if (.text_reads_code(v)) add(at, .fig_deparse(v), list(error = .text_reads_code_words))
    invisible()
  }
  # the arguments of a call by the rows of its function, then what it hands on,
  # as the call of the function it is given.  Gives which of them are a slot
  # `model`
  arguments <- function(e, at) {
    t <- .text_code_args(.text_head(e))
    a <- as.list(e)[-1L]
    if (!length(a)) return(logical())
    nm <- names(a) %||% rep("", length(a))
    f <- .text_call_fun(e)
    called <- .text_arg_names(e, if (nrow(t) || (is.function(f) && any(names(formals(f)) %in% .text_fn_args))) .text_call_methods(e, f))
    package <- if (is.character(a[["package"]])) a[["package"]] else NA_character_
    # (the model its slot `model` names, written out and once)
    of <- which(vapply(called, function(n) length(n) == 1L && identical(.text_code_arg(t, n)$kind, "model"), NA))
    model <- if (length(of) == 1L && (is.character(a[[of]]) || is.name(a[[of]]) || .text_head(a[[of]]) == "::")) {
      m <- .text_named_fns(a[[of]])
      if (length(m) == 1L) .text_head(as.call(list(m[[1L]])))
    }
    if (nrow(t)) for (i in seq_along(a)) {
      v <- a[[i]]
      if (missing(v)) next
      to <- c(at, if (nzchar(nm[i])) nm[i])
      if (is.null(called[[i]])) {
        # (its place cannot be named, the function not installed here: a text
        # is read as code, or as a function's name)
        k <- intersect(c("code", "name", "model"), t$kind)
        if (length(k) && is.character(v)) slot(v, list(kind = k[1L], plain = NA_character_), to, package)
      }
      for (n in called[[i]]) {
        # (one more, that goes into `...`)
        if (!nzchar(n) && !"*" %in% t$arg) next
        here <- if (nzchar(n)) c(at, n) else to
        slot(v, .text_code_arg(t, n), here, package)
        # (a list passed on to another function, or a table: its entries)
        lists <- unique(sub("[$].*$", "", grep("$", t$arg, fixed = TRUE, value = TRUE)))
        for (u in lists[lists == n]) entries(v, t, u, here, model)
      }
    }
    handed <- .text_handed_on(e, called)
    for (v in attr(handed, "untold")) run_time(at, v, "arguments handed on to a function")
    for (h in handed) arguments(h, at)
    vapply(seq_along(a), function(i) {
      any(vapply(called[[i]] %||% character(), function(n) nzchar(n) && identical(.text_code_arg(t, n)$kind, "model"), NA))
    }, NA)
  }
  walk <- function(e, at) {
    if (missing(e)) return(invisible())
    # (a name in backticks too: a column's stands in the messages)
    if (is.character(e) || is.name(e)) return(braces(as.character(e), at))
    if (is.pairlist(e) || is.expression(e)) {
      for (x in as.list(e)) if (!missing(x)) {
        as_value(x, at)
        walk(x, at)
      }
      return(invisible())
    }
    if (!is.call(e) || .text_head(e) %in% c("::", ":::")) return(invisible())
    if (.text_makes_braces(e)) run_time(at, e, "a text with braces made by a call")
    a <- as.list(e)[-1L]
    nm <- names(a) %||% rep("", length(a))
    braces(nm, at)
    model <- arguments(e, at)
    for (i in seq_along(a)) {
      v <- a[[i]]
      if (missing(v)) next
      to <- c(at, if (nzchar(nm[i])) nm[i])
      # (the name after `$` is a column's)
      if (!isTRUE(model[i]) && !(i == 2L && .text_head(e) %in% c("$", "@"))) as_value(v, to)
      walk(v, to)
    }
    if (is.call(e[[1L]])) walk(e[[1L]], at)
    invisible()
  }
  as_value(e, character())
  walk(e, character())
  out
}

# Functions whose value, in a function's place, is a function (or a value
# that is no text): written out, a formula, `pkg::name`, ggplot2's and
# scales' makers of one, a glm's families
.text_gives_fn <- function(h) {
  h %in% c("function", "~", "::", ":::", "labeller", "as_labeller", "waiver", "Negate", "Vectorize", "binomial",
           "gaussian", "Gamma", "inverse.gaussian", "poisson", "quasi", "quasibinomial", "quasipoisson",
           "negative.binomial") ||
    grepl("^(label|format|breaks|pal|transform)_|_(format|pal|trans)$", h)
}

# Whether the value of a call (its function `h`), where a formula or columns are
# taken, is no text: a formula, vars(), a survival outcome, nlme's variances,
# arithmetic.  Any other call may give one: unique("AGE ~ f()"), a column of
# the data (df$W), list(a = "~ f()")$a
.text_gives_formula <- function(h) {
  h %in% c("~", "vars", "Surv", "Surv_CNSR", "waiver", "+", "-", "*", "/", "^", "==", "!=", "<", ">", "<=", ">=", "&", "|", "!") ||
    h == "cov_struct" || grepl("^(var|pd|cor)[A-Z]", h)
}

# The names expressions give a value that is not a function written out
.text_made_names <- function(ex) {
  out <- character()
  walk <- function(e) {
    if (missing(e) || !is.call(e)) return(invisible())
    h <- .text_head(e)
    if (h %in% c("<-", "=", "<<-", "assign") && length(e) >= 3L && (is.name(e[[2L]]) || is.character(e[[2L]])) &&
        !identical(.text_head(e[[3L]]), "function")) out <<- c(out, as.character(e[[2L]]))
    if (h == "function") out <<- c(out, names(e[[2L]]))
    for (x in as.list(e)) walk(x)
  }
  for (e in ex) walk(e)
  unique(out)
}

# An analysis row's `args` (`name = value` pieces, as parsed) as the call of
# its method: a function by its name, or an ARD method's keyword
.text_method_call <- function(method, args) {
  f <- if (is.character(method) && length(method) == 1L && !is.na(method)) method else "ard_"
  if (!grepl("::", f, fixed = TRUE)) {
    m <- tryCatch(tfl_ard_methods(), error = function(e) NULL)
    f <- c(m$call[match(f, m$method)], f)
    f <- f[!is.na(f)][1L]
  }
  as.call(c(list(as.name(sub("^.*:::?", "", f))), args))
}
