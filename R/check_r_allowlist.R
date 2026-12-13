# ============================================================================
#  The R functions an AI-written report SPEC draft may use (spec 5-11-18)
# ----------------------------------------------------------------------------
#  A draft's R runs with the user's rights when its report is built.  The
#  check reads that R statically -- parse(), never run; no data, no
#  package loaded -- and holds each function it calls against one table,
#  inst/spec/ai_r_allowlist.csv (package, name, match, rule, use, note),
#  which the AI kit (tflplanner) reads too, to tell the AI what it may use.
#  A function the table does not allow is an `error` row.  A deny row wins
#  over an allow row.
#
#  The R is found where tfl_check_spec()'s reading of `!r` finds it
#  (.r_walk_report(): every `!r`, and the fields of R of the data and
#  analysis rows, `!r` or not), and in a figure's data steps.  A field that
#  names a function (a card, a value `{fn:, args:, package:}`, an analysis'
#  `method`) may name any function the study's series or the function
#  dictionary registers; only a deny row stops one of those.
#
#  A name written as a value (not called) is held against the table too
#  when it names a function or an environment of base, stats, utils or
#  methods (5-11-18-13): an allowed function may call what it is given.
#  The check fails closed: R it cannot go through is an error row.
#
#  tfl_check_spec() does not run this check: a person's SPEC has no limit.
#  A function named in a string (`method = "coxph"`) is not checked.
# ============================================================================

# The table, read once in a session
.r_allow_store <- new.env(parent = emptyenv())

.r_allow_table <- function() {
  hit <- .r_allow_store$table
  if (!is.null(hit)) return(hit)
  f <- system.file("spec", "ai_r_allowlist.csv", package = "tflspec")
  d <- .csv_read(f, colClasses = "character", na.strings = "")
  d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
  .r_allow_store$table <- d
  d
}

#' The R functions an AI-written report SPEC draft may use
#'
#' The table [tfl_check_r_allowlist()] checks an AI-written draft's R
#' against: one row a function (or the functions whose names start with a
#' prefix, or every function of a package), allowed or denied.  The AI kit
#' lists the allowed rows for the AI.  A function the table has no row for
#' may not be used; a deny row wins over an allow row.
#'
#' @return A data frame, one row of `inst/spec/ai_r_allowlist.csv` a row:
#'   `package` (`base` for an operator; `study` for the study's helper
#'   functions), `name` (the function's name; with `match` `prefix`, the
#'   start of the names; `*`, every function of the package), `match`
#'   (`name` or `prefix`), `rule` (`allow` or `deny`), `use` (where it is
#'   used: `condition`, `derive`, `data`, `cell`, `figure`, `content`,
#'   `any`) and `note` (a short description, for the AI).
#' @seealso [tfl_check_r_allowlist()]
#' @examples
#' a <- tfl_ai_r_allowlist()
#' head(a[a$rule == "allow", c("package", "name", "use")])
#' @export
tfl_ai_r_allowlist <- function() .r_allow_table()

# The rows of the table that stand for every function of their package: name
# `*`, match `name`, rule `deny`.  An allow row is never the whole package
# (a row `*` that allows is the operator `*`, by its name): a change of a
# row cannot allow all of a package.
.r_allow_whole <- function(t) t$name == "*" & t$match == "name" & t$rule == "deny"

# The table's verdict on one function: "deny", "allow" or "none" (no row).
# `package` NA (a function called by its name alone): every package's rows
# but the whole-package ones; else that package's rows.  A deny row of name
# `*` and match `name` is every function of its package (.r_allow_whole()).
# (The operator `*` is the row `*` of match `prefix`: only `*` starts with
# `*`.)
.r_allow_rule <- function(name, package = NA_character_) {
  t <- .r_allow_table()
  whole <- .r_allow_whole(t)
  rows <- if (is.na(package)) !whole else t$package == package
  hit <- rows & (whole | (t$match == "name" & t$name == name) |
                   (t$match == "prefix" & startsWith(name, t$name)))
  if (any(t$rule[hit] == "deny")) "deny" else if (any(t$rule[hit] == "allow")) "allow" else "none"
}

# the deny row's note for a function (why it may not be used)
.r_allow_why <- function(name, package = NA_character_) {
  t <- .r_allow_table()
  whole <- .r_allow_whole(t)
  rows <- if (is.na(package)) !whole else t$package == package
  hit <- rows & t$rule == "deny" & (whole | (t$match == "name" & t$name == name) |
                                      (t$match == "prefix" & startsWith(name, t$name)))
  t$note[hit][1L]
}

#' Check the R functions an AI-written report SPEC draft uses
#'
#' An AI-written report SPEC draft may hold R (`!r` values, and the R
#' fields of its data and analysis rows), which runs with the user's rights
#' when the report is built.  This check reads that R without running it
#' (no data, no package loaded) and reports each function it calls that
#' the table [tfl_ai_r_allowlist()] does not allow.  It is for the drafts
#' the AI writes; [tfl_check_spec()] does not run it, and a SPEC a person
#' writes has no such limit.
#'
#' What is checked:
#' * every `!r` value, where [tfl_check_spec()] reads them, and the R
#'   fields of the data and analysis rows written without `!r` (`where`,
#'   `derive`, `then`, `code`, `args`, `post`), and a figure's data steps;
#' * a call of a function the table does not allow, or denies;
#' * `pkg::fn` and `pkg:::fn`, as the pair;
#' * a call of something that is not a function's name (`(f)(x)`);
#' * a denied function's name used as a value (`lapply(x, system)`);
#' * a name of a function or an environment of base, stats, utils or
#'   methods used as a value (`across(x, cat)`, `.BaseNamespaceEnv$rev`)
#'   when the table does not allow it and it is not a column (a name in
#'   upper case, an argument of `aes()`) or a name the R defines itself (a
#'   formal, a name assigned before); `pkg::name` used as a value, as the
#'   pair;
#' * a value given to the name of an allowed function (`filter <- ...`,
#'   `"paste" <- ...`, a formal `function(x, paste = ...)`);
#' * R that does not read, and R the check cannot go through (it fails
#'   closed);
#' * a list of strings in a field of R, each string;
#' * the text of a figure card's argument that the program writes as code
#'   (a function by its name, `function(x) ...`);
#' * a field that names a function (a card, a value `{fn:, args:,
#'   package:}`, an analysis' `method`): a function the study's series or
#'   the function dictionary registers is allowed when the table does not
#'   deny it; any other is checked against the table.
#'
#' A function named in a string (`method = "coxph", package = "survival"`)
#' is not checked.
#'
#' @param drafts The drafts: report files (`.yml`), a folder of them, a
#'   report ([tfl_output()], [tfl_read_output()]) or a list of reports.
#' @param study The study (its folder, or [tfl_read_study_spec()]'s
#'   value), for its copy of the series (the functions it registers, its
#'   ARD methods); `NULL`: the series' search folders and the core series'
#'   methods.
#' @return A data frame, one row a problem, with [tfl_check_spec()]'s
#'   columns: `output_id`, `part` (the report's key), `item` (the place of
#'   the R, `data$adae_sub$where`), `level` (`error`) and `message` (the
#'   function and the place); and `kind`, the kind of problem: `call` (a
#'   function the table has no row for), `pkg` (a `pkg::name` the table
#'   has no row for), `denied` (a function the table denies), `value` (a
#'   function of base, stats, utils or methods as a value), `nonname` (a
#'   call of something that is not a name), `assign` (a value given to an
#'   allowed function's name), `parse` (R that does not read), `unknown` (a
#'   field naming a function nothing registers or allows), `walk` (R that
#'   could not be checked) or `file` (a file that does not read).  No rows
#'   when the drafts use only allowed functions.
#' @seealso [tfl_ai_r_allowlist()] for the table.
#' @examples
#' d <- tempfile("drafts")
#' dir.create(d)
#' writeLines(c(
#'   "id: T-1",
#'   "kind: table",
#'   "template: {name: tflspec_v1/tflspec_summary}",
#'   "label: Fictional summary",
#'   "data:",
#'   "  - id: adae_sub",
#'   "    from: ADAE",
#'   "    where: !r TRTEMFL == \"Y\" & nchar(Sys.getenv(\"HOME\")) > 0"),
#'   file.path(d, "T-1.yml"))
#' tfl_check_r_allowlist(d)[, c("item", "message")]
#' @export
tfl_check_r_allowlist <- function(drafts, study = NULL) {
  rows <- list(.r_allow_rows())
  outs <- list()
  if (is.character(drafts)) {
    files <- unlist(lapply(drafts, function(p) {
      if (dir.exists(p)) list.files(p, "\\.ya?ml$", recursive = TRUE, full.names = TRUE) else p
    }))
    for (f in files) {
      r <- tryCatch(tfl_read_output(f), error = function(e) e)
      # (a file the report reader refuses -- an id written another way, a
      # key it does not take -- is still checked, as its YAML reads; that
      # problem is the reader's to say)
      if (inherits(r, "error")) {
        y <- tryCatch(.yaml_read(f, handlers = .yaml_handlers()), error = function(e) e)
        if (is.list(y) && !inherits(y, "error")) {
          if (is.null(y$id)) y$id <- sub("\\.ya?ml$", "", basename(f))
          outs <- c(outs, list(y))
          next
        }
      }
      if (inherits(r, "error")) {
        rows[[length(rows) + 1L]] <- .r_allow_rows(
          output_id = sub("\\.ya?ml$", "", basename(f)), part = "file", item = basename(f),
          kind = "file", message = paste("the YAML cannot be read as a report file:",
                                         .ai_one_line(conditionMessage(r))))
        next
      }
      outs <- c(outs, if (inherits(r, "tfl_output")) list(r) else r)
    }
  } else if (inherits(drafts, "tfl_output")) {
    outs <- list(drafts)
  } else if (is.list(drafts)) {
    outs <- drafts
  } else {
    .ard_stop("tfl_check_r_allowlist(): `drafts` is report files, a folder, a report or a list of reports.")
  }
  study_dir <- .series_study_dir(study)
  methods <- .r_allow_methods(study_dir)
  for (i in seq_along(outs)) {
    o <- outs[[i]]
    id <- as.character(unlist(o$id %||% names(outs)[i] %||% i))[1L]
    # (the check fails closed: a report it cannot go through is an error)
    rows[[length(rows) + 1L]] <- tryCatch(
      .r_allow_report(o, id, study_dir, methods),
      error = function(e) .r_allow_rows(id, "file", id, "walk", paste(
        "the R of the report could not be checked:", .ai_one_line(conditionMessage(e)))))
  }
  out <- unique(do.call(rbind, rows))
  rownames(out) <- NULL
  out
}

# The check's rows: .check_rows()'s columns, `level` `error`, and `kind`,
# the kind of problem (`call` a function the table has no row for; `pkg`
# a `pkg::name` the table has no row for; `denied` a function the table
# denies; `value` a function of base, stats, utils or methods written as a
# value; `nonname` a call of something that is not a name; `assign` a
# value given to an allowed function's name; `parse` R that does not read;
# `unknown` a field that names a function nothing registers or allows;
# `walk` R that could not be checked; `file` a file that does not read)
.r_allow_rows <- function(output_id = character(), part = character(), item = character(),
                          kind = character(), message = character()) {
  r <- .check_rows(output_id, part, item, if (length(message)) "error" else character(), message)
  r$kind <- if (nrow(r)) rep(as.character(kind), length.out = nrow(r)) else character()
  r
}

# The ARD methods an analysis may name: the study's copied standard's
# (`study_dir`), else the catalog in use (tfl_ard_methods()); their keywords
# and calls, and the calls of the ARD functions' catalog
.r_allow_methods <- function(study_dir) {
  m <- NULL
  if (!is.null(study_dir)) {
    std <- tryCatch(.study_standards(study_dir)$ard_methods, error = function(e) NULL)
    if (!is.null(std) && !inherits(std, "condition")) {
      m <- tryCatch(.spec_part_file(std, "methods"), error = function(e) NULL)
    }
  }
  if (!is.data.frame(m)) m <- tryCatch(tfl_ard_methods(), error = function(e) NULL)
  fns <- tryCatch(.ard_catalog_rows("functions.csv", "tflspec.ard_functions", "call")$call,
                  error = function(e) character())
  unique(c(as.character(m$method), as.character(m$call), fns))
}

# One report's rows
.r_allow_report <- function(o, id, study_dir, methods) {
  x <- unclass(o)
  fns <- tryCatch(.series_fns_for(o, study_dir), error = function(e) NULL)
  rows <- list(.r_allow_rows())
  add <- function(at, kind, message) {
    rows[[length(rows) + 1L]] <<- .r_allow_rows(output_id = id, part = at[1L],
                                                item = paste(at, collapse = "$"),
                                                kind = kind, message = message)
  }
  # the R: the walker's places (.r_walk_report()), a figure's data steps,
  # and the code a figure's cards make of their text (.fig_item_lang())
  for (lf in .r_allow_leaves(x)) {
    at <- .r_allow_place(lf$at)
    where <- paste(at, collapse = "$")
    if (!is.null(lf$error)) {
      add(at, "walk", sprintf("the R of `%s` could not be checked: %s", where, lf$error))
      next
    }
    ex <- if (!is.null(lf$lang)) lf$lang else .r_allow_parse(lf$text, lf$kinds)
    if (is.character(ex)) {
      add(at, "parse", sprintf("%s (%s)", .r_bad_message(lf$text, ex, lf$tagged), where))
      next
    }
    p <- .r_allow_calls(ex)
    for (j in seq_len(nrow(p))) add(at, p$kind[j], sprintf("%s (%s)", p$message[j], where))
  }
  # the fields that name a function
  for (nf in .r_allow_named(x)) {
    at <- .r_allow_place(nf$at)
    m <- .r_allow_named_problem(nf$fn, nf$package, nf$method, fns, methods)
    if (!is.null(m)) add(at, attr(m, "kind"), sprintf("%s (%s)", m, paste(at, collapse = "$")))
  }
  unique(do.call(rbind, rows))
}

# A place as the report file writes it: the read report's `analysis:`
# (analysis_data, analyses) is the file's `data:` and `analysis:`
.r_allow_place <- function(at) {
  if (length(at) >= 2L && identical(at[1L], "analysis")) {
    if (identical(at[2L], "analysis_data")) return(c("data", at[-(1:2)]))
    if (identical(at[2L], "analyses")) return(c("analysis", at[-(1:2)]))
  }
  at
}

# The texts of a field of R: one string, or each string of a list of them
# (the program pastes them all)
.r_allow_texts <- function(v) {
  if (is.list(v) && !inherits(v, "tfl_r")) v <- unlist(v, use.names = FALSE)
  if (!is.character(v)) return(character())
  v <- as.character(unclass(v))
  v[!is.na(v) & nzchar(trimws(v))]
}

# The R of a report: the walker's leaves (strict: a list of strings in a
# field of R is each string; a key the walker cannot go through is a leaf
# with an `error`), a figure's data steps' fields of R (`where`, `expr`,
# `code`: R; `args`: `name = value` pieces between `|`), `!r` or not, and
# the arguments a figure's cards make code of (.r_allow_fig_leaves()).  A
# text met twice at one place is once.
.r_allow_leaves <- function(x) {
  lv <- .r_report_leaves(x, strict = TRUE)
  # (a report as its YAML reads, not read as a report: its `analysis:` rows
  # by their fields of R too)
  if (is.list(x$analysis) && is.null(names(x$analysis)) && all(vapply(x$analysis, is.list, NA))) {
    lv <- Filter(function(l) !identical(l$at[1L], "analysis"), lv)
    lv <- c(lv, tryCatch(.r_entry_leaves(x$analysis, "analysis", strict = TRUE),
                         error = function(e) list(list(at = "analysis", error = .ai_one_line(conditionMessage(e))))))
  }
  steps <- if (is.list(x$data) && !is.null(names(x$data))) x$data$steps
  if (is.list(steps)) {
    for (i in seq_along(steps)) {
      s <- steps[[i]]
      if (!is.list(s) || inherits(s, "tfl_r")) next
      key <- as.character(unlist(s$name %||% i))[1L]
      for (f in intersect(names(s), c("where", "expr", "code", "args"))) {
        v <- s[[f]]
        for (t in .r_allow_texts(v)) {
          lv[[length(lv) + 1L]] <- list(at = c("data", "steps", key, f), text = t,
                                        kinds = if (identical(f, "args")) "named" else "code",
                                        tagged = inherits(v, "tfl_r"))
        }
      }
    }
  }
  lv <- c(lv, .r_allow_fig_leaves(x))
  key <- vapply(lv, function(l) paste(c(l$at, l$text, l$error, if (!is.null(l$lang)) deparse(l$lang)),
                                      collapse = "\r"), "")
  lv[!duplicated(key)]
}

# The cards of a figure (an item `{fn, args}` of a figure's function) as
# the program writes them (.fig_item_lang()): a text of an argument whose
# type is code (a function by its name, `function(x) ...`, a formula) is
# code there, `!r` or not.  One leaf an argument, its expression as `lang`
# (at the place .r_leaves() gives the argument); a card that cannot be
# written is a leaf with an `error`.
.r_allow_fig_leaves <- function(x) {
  out <- list()
  scan <- function(v, at) {
    if (inherits(v, "tfl_r") || !is.list(v)) return(invisible())
    fn <- v$fn
    if (is.character(fn) && length(fn) == 1L && !is.na(fn) && is.list(v$args %||% list()) &&
        isTRUE(tryCatch(.fig_is_figure_fn(fn), error = function(e) FALSE))) {
      e <- tryCatch(suppressWarnings(.fig_item_lang(v)), error = function(e) e)
      if (inherits(e, "error")) {
        out[[length(out) + 1L]] <<- list(at = at, error = .ai_one_line(conditionMessage(e)))
      } else if (is.call(e)) {
        a <- as.list(e)[-1L]
        nm <- names(a) %||% rep("", length(a))
        for (i in seq_along(a)) {
          out[[length(out) + 1L]] <<- list(at = c(at, "args", if (nzchar(nm[i])) nm[i] else i),
                                           lang = a[i])
        }
      }
    }
    nm <- names(v) %||% rep("", length(v))
    f <- vapply(v, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
    nm[!nzchar(nm)] <- ifelse(nzchar(f), f, as.character(seq_along(v)))[!nzchar(nm)]
    for (i in seq_along(v)) scan(v[[i]], c(at, nm[i]))
    invisible()
  }
  for (k in names(x)) scan(x[[k]], k)
  out
}

# The expressions of a text, by the kinds of its slot (as
# .r_parse_problem() reads them): `args` a call's arguments; `derive` and
# `named` pieces between `|`, each `name = expression`; `post` steps
# between `|`; else R.  The parser's message when it does not read.
.r_allow_parse <- function(text, kinds = character()) {
  rd <- function(t) parse(text = t, keep.source = FALSE)
  tryCatch({
    if ("args" %in% kinds) {
      as.list(rd(paste0("f(", text, "\n)"))[[1L]])[-1L]
    } else if (any(c("derive", "named") %in% kinds)) {
      unlist(lapply(.split_bar(text), function(p) as.list(rd(sprintf("list(%s)", p))[[1L]])[-1L]),
             recursive = FALSE)
    } else if ("post" %in% kinds) {
      unlist(lapply(.split_post(text), function(p) as.list(rd(p))), recursive = FALSE)
    } else {
      as.list(rd(text))
    }
  }, error = function(e) .r_parse_message(conditionMessage(e), text))
}

# The packages whose functions and environments a name written as a value
# is held against (spec 5-11-18-13): R's own, always loaded.  The check
# reads their namespaces; it runs nothing and loads no other package.
.r_allow_value_pkgs <- c("base", "stats", "utils", "methods")

# The package of base, stats, utils or methods that has a function or an
# environment of the name `nm`, or NA
.r_allow_value_pkg <- function(nm) {
  for (p in .r_allow_value_pkgs) {
    ns <- asNamespace(p)
    if (!exists(nm, envir = ns, inherits = FALSE)) next
    v <- get0(nm, envir = ns, inherits = FALSE)
    if (is.function(v) || is.environment(v)) return(p)
  }
  NA_character_
}

# Is a name, by ADaM's way of naming, a column of the data: letters in
# upper case, digits and `_` (AGE, TRT01A, AVALC).  R has no function of
# such a name that an AI-written draft could misuse as a value (I, C, D,
# AIC ...).
.r_allow_column <- function(nm) grepl("^[A-Z][A-Z0-9_]*$", nm)

# The names the program gives the R it runs: `data`, the analysis data of
# an analysis' `code` and of a rework's steps
.r_allow_provided <- "data"

# The calls whose arguments written as a bare name are columns of the data
# (a figure's mapping, its facets): `aes(x = time)`, `vars(SEX)`,
# `after_stat(density)`
.r_allow_mask_fns <- c("aes", "vars", "after_stat", "after_scale", "stage")

# The problems of the calls and values of the expressions `ex` (statements
# in order): a data frame, `kind` (call, pkg, denied, value, nonname,
# assign) and `message`.  A name the R itself defines is not a package's
# function where it is used as a value (5-11-18-13): a function's formal in
# its body, and a name assigned by a statement (of the text, or of a
# function's body; not inside another call) in the statements after it.
.r_allow_calls <- function(ex) {
  kinds <- character()
  out <- character()
  say <- function(k, m) {
    kinds[[length(kinds) + 1L]] <<- k
    out[[length(out) + 1L]] <<- m
  }
  fn_text <- function(name, package = NA_character_) {
    if (is.na(package)) sprintf("`%s()`", name) else sprintf("`%s::%s()`", package, name)
  }
  judge <- function(name, package = NA_character_) {
    v <- .r_allow_rule(name, package)
    if (identical(v, "deny")) {
      say("denied", sprintf("%s may not be used in an AI-written draft (%s)", fn_text(name, package),
                            .r_allow_why(name, package)))
    } else if (identical(v, "none")) {
      say(if (is.na(package)) "call" else "pkg",
          sprintf("%s is not a function an AI-written draft may call", fn_text(name, package)))
    }
  }
  # a name given a value (an assignment's left, a formal): not one of the
  # allowed functions' names (5-11-18-11)
  given <- function(nm, how) {
    if (nzchar(nm) && identical(.r_allow_rule(nm), "allow")) {
      say("assign", sprintf("%s gives a value to `%s`, the name of a function of the allowed list: use another name",
                            how, nm))
    }
  }
  # a name written as a value (5-11-18-10, 5-11-18-13); `column`: where a
  # bare name is a column (an argument of aes())
  value <- function(nm, scope, column = FALSE) {
    if (!nzchar(nm)) return(invisible())
    v <- .r_allow_rule(nm)
    if (identical(v, "deny")) {
      say("denied", sprintf("`%s` is a function or an environment an AI-written draft may not use, here as a value", nm))
      return(invisible())
    }
    if (column || identical(v, "allow") || .r_allow_column(nm) || nm %in% .r_allow_provided ||
        exists(nm, envir = scope, inherits = TRUE)) return(invisible())
    p <- .r_allow_value_pkg(nm)
    if (!is.na(p)) {
      say("value", sprintf(paste("`%s` is a function or an environment of %s that an AI-written draft may",
                                 "not use, here as a value (not on the allowed list)"), nm, p))
    }
    invisible()
  }
  # `pkg::name` written as a value: the pair against the table
  pkg_value <- function(name, package) {
    v <- .r_allow_rule(name, package)
    if (identical(v, "deny")) {
      say("denied", sprintf("`%s::%s` may not be used in an AI-written draft (%s), here as a value",
                            package, name, .r_allow_why(name, package)))
    } else if (identical(v, "none")) {
      say("pkg", sprintf("`%s::%s` is not a function an AI-written draft may use, here as a value",
                         package, name))
    }
  }
  is_ns <- function(e) is.call(e) && is.name(e[[1L]]) && as.character(e[[1L]]) %in% c("::", ":::")
  head_name <- function(e) {
    f <- e[[1L]]
    if (is.name(f)) as.character(f) else if (is_ns(f)) as.character(f[[3L]]) else ""
  }
  # the left of an assignment as a name (a name, or a name written as a string)
  lhs_name <- function(e) {
    if (!is.call(e) || !is.name(e[[1L]]) || !as.character(e[[1L]]) %in% c("<-", "=") || length(e) != 3L) {
      return(NA_character_)
    }
    l <- e[[2L]]
    if (is.name(l) || (is.character(l) && length(l) == 1L)) as.character(l) else NA_character_
  }
  # statements in order, in a scope: a `{` among them is statements too;
  # a name a statement assigns is defined for the statements after it
  stmts <- function(es, scope) {
    for (i in seq_along(es)) {
      s <- es[[i]]
      if (missing(s)) next
      if (is.call(s) && identical(s[[1L]], as.name("{"))) {
        judge("{")
        stmts(as.list(s)[-1L], scope)
        next
      }
      walk(s, scope)
      nm <- lhs_name(s)
      if (!is.na(nm) && nzchar(nm)) assign(nm, TRUE, envir = scope)
    }
    invisible()
  }
  walk <- function(e, scope, column = FALSE) {
    if (missing(e)) return(invisible())
    if (is.name(e)) return(value(as.character(e), scope, column))
    if (!is.call(e)) return(invisible())
    f <- e[[1L]]
    args <- as.list(e)[-1L]
    if (is_ns(e)) {
      pkg_value(as.character(e[[3L]]), as.character(e[[2L]]))
      return(invisible())
    }
    if (is.name(f)) {
      op <- as.character(f)
      judge(op)
      if (op == "function") {
        # (its formals are its own names, in its defaults and its body)
        inner <- new.env(parent = scope)
        fm <- e[[2L]]
        for (nm in names(fm)) {
          given(nm, sprintf("the formal `%s` of a function", nm))
          if (nzchar(nm)) assign(nm, TRUE, envir = inner)
        }
        for (i in seq_along(fm)) walk(fm[[i]], inner)
        stmts(list(e[[3L]]), inner)
        return(invisible())
      }
      if (op %in% c("$", "@")) {
        # (the right is a column's or an element's name; the left is a value)
        walk(e[[2L]], scope)
        return(invisible())
      }
      if (op %in% c("<-", "=", "<<-") && length(e) == 3L) {
        lhs <- e[[2L]]
        if (is.name(lhs) || (is.character(lhs) && length(lhs) == 1L)) {
          given(as.character(lhs), sprintf("`%s %s ...`", as.character(lhs), op))
        } else if (is.call(lhs) && is.name(lhs[[1L]])) {
          # (`levels(x) <- v` calls `levels<-`)
          judge(paste0(as.character(lhs[[1L]]), "<-"))
          la <- as.list(lhs)[-1L]
          for (i in seq_along(la)) walk(la[[i]], scope)
        } else {
          walk(lhs, scope)
        }
        walk(e[[3L]], scope)
        return(invisible())
      }
    } else if (is_ns(f)) {
      judge(as.character(f[[3L]]), as.character(f[[2L]]))
    } else {
      shown <- paste(deparse(e, width.cutoff = 500L), collapse = " ")
      if (nchar(shown) > 60L) shown <- paste0(substr(shown, 1L, 57L), "...")
      say("nonname", sprintf("`%s` calls something that is not a function's name", shown))
      walk(f, scope)
    }
    mask <- head_name(e) %in% .r_allow_mask_fns
    for (i in seq_along(args)) walk(args[[i]], scope, column = mask)
    invisible()
  }
  stmts(ex, new.env(parent = emptyenv()))
  unique(data.frame(kind = kinds, message = out, stringsAsFactors = FALSE))
}

# Every field of a report that names a function: an item or value with a
# `fn` (and its `package`), and an analysis' `method`.  Its place (an item
# without a name by its function's, as the walker), the name, the package
# (NA) and whether it is a method.
.r_allow_named <- function(x) {
  out <- list()
  scan <- function(v, at) {
    if (inherits(v, "tfl_r") || !is.list(v)) return(invisible())
    if (is.character(v$fn) && length(v$fn) == 1L && !is.na(v$fn) && nzchar(v$fn)) {
      pk <- if (is.character(v$package) && length(v$package) == 1L) v$package else NA_character_
      out[[length(out) + 1L]] <<- list(at = at, fn = v$fn, package = pk, method = FALSE)
    }
    # (a card in its short form, as a report's YAML writes it, not read as a
    # report: `content: [- readLines: {con: a}]`, a map of one key)
    if (identical(at[1L], "content") && is.null(names(v))) {
      for (i in seq_along(v)) {
        e <- v[[i]]
        k <- names(e)
        if (is.list(e) && !inherits(e, "tfl_r") && length(e) == 1L && length(k) == 1L && nzchar(k) &&
            is.null(e$fn)) {
          out[[length(out) + 1L]] <<- list(at = c(at, k), fn = k, package = NA_character_, method = FALSE)
        }
      }
    }
    nm <- names(v) %||% rep("", length(v))
    fn <- vapply(v, function(e) if (is.list(e) && is.character(e$fn)) e$fn[1L] else "", "")
    nm[!nzchar(nm)] <- ifelse(nzchar(fn), fn, as.character(seq_along(v)))[!nzchar(nm)]
    for (i in seq_along(v)) scan(v[[i]], c(at, nm[i]))
    invisible()
  }
  for (k in names(x)) scan(x[[k]], k)
  an <- if (is.list(x$ard)) x$ard$analyses
  # (a report as its YAML reads: its `analysis:` rows)
  raw <- is.list(x$analysis) && is.null(names(x$analysis))
  if (raw) an <- x$analysis
  for (i in seq_along(an)) {
    e <- an[[i]]
    m <- if (is.list(e)) e$method
    if (!is.character(m) || length(m) != 1L || is.na(m) || !nzchar(m) || inherits(m, "tfl_r")) next
    key <- as.character(unlist(e$id %||% i))[1L]
    out[[length(out) + 1L]] <- list(at = c("analysis", if (!raw) "analyses", key, "method"), fn = m,
                                    package = NA_character_, method = TRUE)
  }
  out
}

# The problem of a field that names a function, or NULL.  Registered (in
# the function dictionary, the series' functions `fns`, the ARD methods and
# functions `methods`): allowed unless the table denies it.  Else held
# against the table.
.r_allow_named_problem <- function(fn, package, method, fns, methods) {
  name <- sub("^.*:::?", "", fn)
  if (grepl("::", fn, fixed = TRUE)) package <- sub(":::?.*$", "", fn)
  shown <- if (is.na(package)) sprintf("`%s()`", name) else sprintf("`%s::%s()`", package, name)
  denied <- function() {
    structure(sprintf("%s may not be used in an AI-written draft (%s)", shown, .r_allow_why(name, package)),
              kind = "denied")
  }
  if (.r_allow_registered(name, package, method, fns, methods)) {
    if (!identical(.r_allow_rule(name, package), "deny")) return(NULL)
    return(denied())
  }
  v <- .r_allow_rule(name, package)
  if (identical(v, "allow")) return(NULL)
  if (identical(v, "deny")) return(denied())
  structure(sprintf("%s is not a function an AI-written draft may call: it is not in the function dictionary, the series' functions or the allowed list",
                    shown), kind = "unknown")
}

# Is a function registered: an ARD method or function (a method), the
# function dictionary's (its package the entry's), or the series'
.r_allow_registered <- function(name, package, method, fns, methods) {
  full <- if (is.na(package)) name else paste0(package, "::", name)
  # (a method's keyword is registered without a package; with one, only the
  # pair the catalog names: `tools::continuous` is not `continuous`)
  if (method && (full %in% methods || (is.na(package) && name %in% methods))) return(TRUE)
  if (full %in% methods) return(TRUE)
  ent <- .schema_all()[[name]]
  if (!is.null(ent) && (is.na(package) || identical(package, ent$package %||% "rtfreporter"))) return(TRUE)
  if (length(fns)) {
    k <- names(fns)
    if (full %in% k || (is.na(package) && name %in% sub("^.*::", "", k))) return(TRUE)
  }
  FALSE
}
