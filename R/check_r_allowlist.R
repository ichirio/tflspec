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

# The table's verdict on one function: "deny", "allow" or "none" (no row).
# `package` NA (a function called by its name alone): every package's rows
# but the whole-package ones; else that package's rows.  A row of name `*`
# and match `name` is every function of its package.  (The operator `*` is the
# row `*` of match `prefix`: only `*` starts with `*`.)
.r_allow_rule <- function(name, package = NA_character_) {
  t <- .r_allow_table()
  whole <- t$name == "*" & t$match == "name"
  rows <- if (is.na(package)) !whole else t$package == package
  hit <- rows & (whole | (t$match == "name" & t$name == name) |
                   (t$match == "prefix" & startsWith(name, t$name)))
  if (any(t$rule[hit] == "deny")) "deny" else if (any(t$rule[hit] == "allow")) "allow" else "none"
}

# the deny row's note for a function (why it may not be used)
.r_allow_why <- function(name, package = NA_character_) {
  t <- .r_allow_table()
  whole <- t$name == "*" & t$match == "name"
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
#' * a value given to the name of an allowed function (`filter <- ...`);
#' * R that does not read;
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
#'   function and the place).  No rows when the drafts use only allowed
#'   functions.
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
  rows <- list(.check_rows())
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
        rows[[length(rows) + 1L]] <- .check_rows(
          output_id = sub("\\.ya?ml$", "", basename(f)), part = "file", item = basename(f),
          level = "error", message = paste("the YAML cannot be read as a report file:",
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
    rows[[length(rows) + 1L]] <- .r_allow_report(o, id, study_dir, methods)
  }
  out <- unique(do.call(rbind, rows))
  rownames(out) <- NULL
  out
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
  rows <- list(.check_rows())
  add <- function(at, message) {
    rows[[length(rows) + 1L]] <<- .check_rows(output_id = id, part = at[1L],
                                              item = paste(at, collapse = "$"),
                                              level = "error", message = message)
  }
  # the R: the walker's places (.r_walk_report()), and a figure's data steps
  for (lf in .r_allow_leaves(x)) {
    at <- .r_allow_place(lf$at)
    where <- paste(at, collapse = "$")
    ex <- .r_allow_parse(lf$text, lf$kinds)
    if (is.character(ex)) {
      add(at, sprintf("%s (%s)", .r_bad_message(lf$text, ex, lf$tagged), where))
      next
    }
    for (m in .r_allow_calls(ex)) add(at, sprintf("%s (%s)", m, where))
  }
  # the fields that name a function
  for (nf in .r_allow_named(x)) {
    at <- .r_allow_place(nf$at)
    m <- .r_allow_named_problem(nf$fn, nf$package, nf$method, fns, methods)
    if (!is.null(m)) add(at, sprintf("%s (%s)", m, paste(at, collapse = "$")))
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

# The R of a report: the walker's leaves, and a figure's data steps' fields
# of R (`where`, `expr`, `code`: R; `args`: `name = value` pieces between
# `|`), `!r` or not.  A text met twice at one place is once.
.r_allow_leaves <- function(x) {
  lv <- .r_report_leaves(x)
  # (a report as its YAML reads, not read as a report: its `analysis:` rows
  # by their fields of R too)
  if (is.list(x$analysis) && is.null(names(x$analysis)) && all(vapply(x$analysis, is.list, NA))) {
    lv <- Filter(function(l) !identical(l$at[1L], "analysis"), lv)
    lv <- c(lv, tryCatch(.r_entry_leaves(x$analysis, "analysis"), error = function(e) list()))
  }
  steps <- if (is.list(x$data) && !is.null(names(x$data))) x$data$steps
  if (is.list(steps)) {
    for (i in seq_along(steps)) {
      s <- steps[[i]]
      if (!is.list(s) || inherits(s, "tfl_r")) next
      key <- as.character(unlist(s$name %||% i))[1L]
      for (f in intersect(names(s), c("where", "expr", "code", "args"))) {
        v <- s[[f]]
        if (!is.character(v) || length(v) != 1L || is.na(v) || !nzchar(trimws(v))) next
        lv[[length(lv) + 1L]] <- list(at = c("data", "steps", key, f), text = as.character(unclass(v)),
                                      kinds = if (identical(f, "args")) "named" else "code",
                                      tagged = inherits(v, "tfl_r"))
      }
    }
  }
  key <- vapply(lv, function(l) paste(c(l$at, l$text), collapse = "\r"), "")
  lv[!duplicated(key)]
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

# The problems of the calls of the expressions `ex`: one text each
.r_allow_calls <- function(ex) {
  out <- character()
  say <- function(m) out[[length(out) + 1L]] <<- m
  fn_text <- function(name, package = NA_character_) {
    if (is.na(package)) sprintf("`%s()`", name) else sprintf("`%s::%s()`", package, name)
  }
  judge <- function(name, package = NA_character_) {
    v <- .r_allow_rule(name, package)
    if (identical(v, "deny")) {
      say(sprintf("%s may not be used in an AI-written draft (%s)", fn_text(name, package),
                  .r_allow_why(name, package)))
    } else if (identical(v, "none")) {
      say(sprintf("%s is not a function an AI-written draft may call", fn_text(name, package)))
    }
  }
  walk <- function(e) {
    if (missing(e)) return(invisible())
    if (is.name(e)) {
      nm <- as.character(e)
      if (nzchar(nm) && identical(.r_allow_rule(nm), "deny")) {
        say(sprintf("`%s` is a function an AI-written draft may not use, here as a value", nm))
      }
      return(invisible())
    }
    if (!is.call(e)) return(invisible())
    f <- e[[1L]]
    args <- as.list(e)[-1L]
    if (is.name(f)) {
      fn <- as.character(f)
      if (fn %in% c("::", ":::")) {
        judge(as.character(e[[3L]]), as.character(e[[2L]]))
        return(invisible())
      }
      judge(fn)
      if (identical(fn, "function")) {
        fm <- as.list(e[[2L]])
        for (i in seq_along(fm)) walk(fm[[i]])
        walk(e[[3L]])
        return(invisible())
      }
      if (fn %in% c("$", "@")) {
        walk(e[[2L]])
        return(invisible())
      }
      if (fn %in% c("<-", "=", "<<-") && length(e) == 3L) {
        lhs <- e[[2L]]
        if (is.name(lhs)) {
          if (identical(.r_allow_rule(as.character(lhs)), "allow")) {
            say(sprintf("`%s %s ...` gives a value to `%s`, the name of a function of the allowed list: use another name",
                        as.character(lhs), fn, as.character(lhs)))
          }
        } else if (is.call(lhs) && is.name(lhs[[1L]])) {
          # (`levels(x) <- v` calls `levels<-`)
          judge(paste0(as.character(lhs[[1L]]), "<-"))
          la <- as.list(lhs)[-1L]
          for (i in seq_along(la)) walk(la[[i]])
        } else {
          walk(lhs)
        }
        walk(e[[3L]])
        return(invisible())
      }
    } else if (is.call(f) && is.name(f[[1L]]) && as.character(f[[1L]]) %in% c("::", ":::")) {
      judge(as.character(f[[3L]]), as.character(f[[2L]]))
    } else {
      shown <- paste(deparse(e, width.cutoff = 500L), collapse = " ")
      if (nchar(shown) > 60L) shown <- paste0(substr(shown, 1L, 57L), "...")
      say(sprintf("`%s` calls something that is not a function's name", shown))
      walk(f)
    }
    for (i in seq_along(args)) walk(args[[i]])
    invisible()
  }
  for (i in seq_along(ex)) walk(ex[[i]])
  unique(out)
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
  if (.r_allow_registered(name, package, method, fns, methods)) {
    if (!identical(.r_allow_rule(name, package), "deny")) return(NULL)
    return(sprintf("%s may not be used in an AI-written draft (%s)", shown,
                   .r_allow_why(name, package)))
  }
  v <- .r_allow_rule(name, package)
  if (identical(v, "allow")) return(NULL)
  if (identical(v, "deny")) {
    return(sprintf("%s may not be used in an AI-written draft (%s)", shown, .r_allow_why(name, package)))
  }
  sprintf("%s is not a function an AI-written draft may call: it is not in the function dictionary, the series' functions or the allowed list",
          shown)
}

# Is a function registered: an ARD method or function (a method), the
# function dictionary's (its package the entry's), or the series'
.r_allow_registered <- function(name, package, method, fns, methods) {
  full <- if (is.na(package)) name else paste0(package, "::", name)
  if (method && (full %in% methods || name %in% methods)) return(TRUE)
  if (full %in% methods) return(TRUE)
  ent <- .schema_all()[[name]]
  if (!is.null(ent) && (is.na(package) || identical(package, ent$package %||% "rtfreporter"))) return(TRUE)
  if (length(fns)) {
    k <- names(fns)
    if (full %in% k || (is.na(package) && name %in% sub("^.*::", "", k))) return(TRUE)
  }
  FALSE
}
