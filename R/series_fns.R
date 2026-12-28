# ============================================================================
#  A series' own R functions, called by a template's cards (tflspec#1096)
# ----------------------------------------------------------------------------
#  A series folder is an R package's source (canon 12-04): its functions in
#  R/, one a file, each defined in its roxygen comments.  A function with a
#  `@section tflspec:` (a ```yaml block, a function dictionary entry with the
#  keys of inst/spec/schema.yml's) is in the dictionary of that series'
#  templates: its argument names and defaults are its formals, an
#  argument's description its `@param`.  The file is parsed, never run; only
#  the `function(...)` expression is evaluated, in baseenv(), for its
#  formals.  Without R/ the definitions come from the installed package
#  named by series.yml's `package:` (its Rd's `\section{tflspec}`).
#
#  The entries are keyed by package and function (`demoseries::km_curves`).
#  A template sees tflspec's dictionary and its own series' functions only:
#  .with_series_fns() sets the code-context entry `series_fns` from a
#  report's template while its cards are resolved, written or checked, and
#  tfl_schema() looks there for a name its file does not have.  A program
#  calls them bare, `km_curves(...)`; study_setup.R loads them (source() of
#  the study copy's R/, or library(<package>)).
# ============================================================================

# ---- where R/ is ----------------------------------------------------------

# The R/ folder of a series found at `path` (its series.yml's folder): R/
# beside it, or ../R when the folder is a package source's inst/; NULL when
# neither is there
.series_fns_dir <- function(path) {
  own <- file.path(path, "R")
  if (dir.exists(own)) return(own)
  if (identical(basename(path), "inst")) {
    up <- file.path(dirname(path), "R")
    if (dir.exists(up)) return(up)
  }
  NULL
}

# the R files of a series' R/ folder, sorted
.series_fns_files <- function(dir) {
  if (is.null(dir)) return(character())
  sort(list.files(dir, "[.][Rr]$", full.names = TRUE))
}

# The DESCRIPTION of a series' package source, when there is one: beside
# series.yml, or one up from inst/
.series_description <- function(path) {
  f <- c(file.path(path, "DESCRIPTION"),
         if (identical(basename(path), "inst")) file.path(dirname(path), "DESCRIPTION"))
  f <- f[file.exists(f)]
  if (length(f)) f[[1L]]
}

# ---- the package name -------------------------------------------------------

# series.yml's `package:` checked: one name, required when the series has R
# functions, equal to its DESCRIPTION's Package: when there is one
.series_package <- function(y, path, series, file, fn) {
  pkg <- y$package
  if (!is.null(pkg) && (!is.character(pkg) || length(pkg) != 1L || is.na(pkg) ||
                          !grepl("^[A-Za-z][A-Za-z0-9.]*$", pkg))) {
    stop(fn, ": series \"", series, "\": package: is the R package's name (one name); got ",
         .what(pkg), ".", call. = FALSE)
  }
  if (is.null(pkg) && length(.series_fns_files(.series_fns_dir(path)))) {
    stop(fn, ": series \"", series, "\" has R functions (", .series_fns_dir(path),
         ") but its series.yml gives no `package:`; write `package: <the R package's name>` ",
         "(", file, ").", call. = FALSE)
  }
  desc <- .series_description(path)
  if (!is.null(desc) && !is.null(pkg)) {
    dp <- tryCatch(unname(read.dcf(desc, fields = "Package")[1L, 1L]), error = function(e) NA)
    if (!identical(dp, pkg)) {
      stop(fn, ": series \"", series, "\": series.yml says package: ", pkg, " and ", desc,
           " says Package: ", dp, "; they are one name.", call. = FALSE)
    }
  }
  pkg
}

# ---- the functions ----------------------------------------------------------

# The functions of a series (its tfl_series_read()'s `functions`): its
# entries keyed `package::function`, with attribute "undefined", the
# functions it has with no `@section tflspec:` (and the names of its wrong
# files), and attribute "wrong", a wrong file's words by its name (a file
# that does not read as R, holds more than one function, is not named after
# its function, or has a tflspec section the reader stops on: the other
# files' functions stay known, #1618).  From R/ when it is there,
# else from the installed package; none when the series names no package.
.series_fns_read <- function(path, pkg, series, fn = "tfl_series_read()") {
  none <- structure(list(), names = character(), undefined = character(), wrong = character())
  if (is.null(pkg)) return(none)
  files <- .series_fns_files(.series_fns_dir(path))
  key <- paste(c(path, pkg, files, .file_md5(files)), collapse = "|")
  hit <- .series_fns_cache[[key]]
  if (!is.null(hit)) return(hit)
  out <- if (length(files)) {
    .series_fns_from_files(files, pkg, series, fn)
  } else if (requireNamespace(pkg, quietly = TRUE)) {
    .series_fns_from_installed(pkg, series, fn)
  } else {
    none
  }
  assign(key, out, envir = .series_fns_cache)
  out
}
.series_fns_cache <- new.env(parent = emptyenv())

.series_fns_from_files <- function(files, pkg, series, fn) {
  ents <- list()
  undefined <- character()
  wrong <- character()
  for (f in files) {
    one <- tryCatch(.series_fn_file(f, pkg, series, fn), error = function(e) e)
    if (inherits(one, "error")) {
      # (a wrong file: its words beside, its name known as `undefined`'s are;
      # the other files' functions stay, #1618)
      nm <- sub("[.][Rr]$", "", basename(f))
      wrong[[nm]] <- conditionMessage(one)
      undefined <- c(undefined, nm)
    } else if (is.null(one$entry)) {
      undefined <- c(undefined, one$name)
    } else {
      ents[[paste0(pkg, "::", one$name)]] <- one$entry
    }
  }
  structure(ents, undefined = undefined, wrong = wrong)
}

# One R file: its one `name <- function(...)` (parsed, never run), its
# roxygen block, its entry (NULL with no tflspec section)
.series_fn_file <- function(f, pkg, series, fn) {
  where <- sprintf("%s: series \"%s\": %s", fn, series, f)
  lines <- readLines(f, encoding = "UTF-8", warn = FALSE)
  ex <- tryCatch(parse(text = lines, keep.source = TRUE, encoding = "UTF-8"),
                 error = function(e) e)
  if (inherits(ex, "error")) {
    stop(where, ": does not read as R: ", conditionMessage(ex), call. = FALSE)
  }
  nm <- sub("[.][Rr]$", "", basename(f))
  is_def <- function(e) {
    is.call(e) && (identical(e[[1L]], as.name("<-")) || identical(e[[1L]], as.name("="))) &&
      length(e) == 3L && is.name(e[[2L]]) &&
      is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function"))
  }
  if (length(ex) != 1L || !is_def(ex[[1L]])) {
    defs <- vapply(ex, is_def, NA)
    stop(where, ": a series' R file holds one function, `", nm, " <- function(...)`, and ",
         "comments only; ", if (sum(defs) > 1L) sprintf("it defines %d functions", sum(defs))
         else "it has other code at its top level", " (one function a file, the file its name).",
         call. = FALSE)
  }
  e <- ex[[1L]]
  if (!identical(as.character(e[[2L]]), nm)) {
    stop(where, ": the file defines `", as.character(e[[2L]]), "`; a series' R file is named ",
         "after its function (", as.character(e[[2L]]), ".R).", call. = FALSE)
  }
  # (the function expression alone, in base R: no body, no default runs)
  fo <- formals(eval(e[[3L]], baseenv()))
  # the roxygen block right above the function
  at <- utils::getSrcLocation(ex, "line", first = TRUE)[[1L]]
  above <- if (at > 1L) lines[seq_len(at - 1L)] else character()
  keep <- rev(cumsum(rev(!grepl("^\\s*#'", above))) == 0L)
  rox <- sub("^\\s*#' ?", "", above[keep])
  yml <- .series_fn_rox_yaml(rox, where)
  if (is.null(yml)) return(list(name = nm, entry = NULL))
  ent <- .series_fn_entry(yml, fo, .series_fn_rox_params(rox), pkg, nm, where)
  list(name = nm, entry = ent)
}

# the ```yaml block of a roxygen block's `@section tflspec:`, read; NULL
# when there is no such section
.series_fn_rox_yaml <- function(rox, where) {
  at <- grep("^@section\\s+tflspec\\s*:\\s*$", rox)
  if (!length(at)) return(NULL)
  rest <- rox[seq.int(at[[1L]] + 1L, length.out = max(0L, length(rox) - at[[1L]]))]
  open <- grep("^```\\s*ya?ml\\s*$", rest)
  close <- grep("^```\\s*$", rest)
  close <- close[close > (open[1L] %||% 0L)]
  if (!length(open) || !length(close)) {
    stop(where, ": its `@section tflspec:` holds a ```yaml block (the function's definition).",
         call. = FALSE)
  }
  txt <- rest[seq.int(open[[1L]] + 1L, length.out = close[[1L]] - open[[1L]] - 1L)]
  .series_fn_yaml(txt, where)
}

.series_fn_yaml <- function(txt, where) {
  y <- tryCatch(yaml::yaml.load(paste(txt, collapse = "\n"), handlers = .yaml_handlers()),
                error = function(e) e)
  if (inherits(y, "error")) {
    stop(where, ": its tflspec section is not YAML: ", conditionMessage(y), call. = FALSE)
  }
  if (!is.list(y) || is.null(names(y))) {
    stop(where, ": its tflspec section is a map, a function dictionary entry (label:, args: ...).",
         call. = FALSE)
  }
  y
}

# a roxygen block's @param texts by name (a text runs on to the next tag)
.series_fn_rox_params <- function(rox) {
  out <- list()
  cur <- NULL
  for (l in rox) {
    if (grepl("^@", l)) {
      cur <- NULL
      m <- regmatches(l, regexec("^@param\\s+([^[:space:]]+)\\s*(.*)$", l))[[1L]]
      if (length(m)) {
        for (p in strsplit(m[[2L]], ",", fixed = TRUE)[[1L]]) out[[p]] <- m[[3L]]
        cur <- strsplit(m[[2L]], ",", fixed = TRUE)[[1L]]
      }
    } else if (!is.null(cur) && nzchar(trimws(l))) {
      for (p in cur) out[[p]] <- paste(out[[p]], trimws(l))
    }
  }
  vapply(out, trimws, "")
}

# The keys a series function's entry takes: those of inst/spec/schema.yml's
# entries (an entry's own and an argument's)
.series_fn_keys <- function() {
  s <- .schema_all(figure = FALSE)
  list(entry = unique(unlist(lapply(s, names))),
       arg = unique(unlist(lapply(s, function(e) unlist(lapply(e$args, names))))))
}

# The entry: the YAML checked as a schema.yml entry is (its keys, its
# arguments' types), its package the series', the arguments' names from the
# formals (the YAML's must be formals), a description from @param where the
# YAML gives none; then the formals' fields (.schema_formals_fields())
.series_fn_entry <- function(y, fo, params, pkg, nm, where) {
  keys <- .series_fn_keys()
  bad <- setdiff(names(y), keys$entry)
  if (length(bad)) {
    stop(where, ": its tflspec section has a key a function's entry does not take: ",
         paste0("`", bad, "`", collapse = ", "), " (it takes ",
         paste0("`", sort(keys$entry), "`", collapse = ", "), ").", call. = FALSE)
  }
  if (!is.null(y$package) && !identical(y$package, pkg)) {
    stop(where, ": its tflspec section says package: ", y$package, "; the series' package is ",
         pkg, " (leave package: out).", call. = FALSE)
  }
  args <- y$args %||% list()
  if (length(args) && (!is.list(args) || is.null(names(args)))) {
    stop(where, ": args: is a map, one argument a key.", call. = FALSE)
  }
  formal <- setdiff(names(fo), "...")
  bad <- setdiff(names(args), formal)
  if (length(bad)) {
    stop(where, ": args: ", paste0("`", bad, "`", collapse = ", "), " is not an argument of ",
         nm, "() (its arguments are its formals: ", paste(formal, collapse = ", "), ").",
         call. = FALSE)
  }
  for (a in names(args)) {
    d <- args[[a]]
    if (!is.list(d) || is.null(names(d))) {
      stop(where, ": args: ", a, " is a map (type:, label: ...).", call. = FALSE)
    }
    bad <- setdiff(names(d), keys$arg)
    if (length(bad)) {
      stop(where, ": args: ", a, ": a key an argument does not take: ",
           paste0("`", bad, "`", collapse = ", "), ".", call. = FALSE)
    }
    if (!is.null(d$type)) {
      ok <- tryCatch({
        .schema_type(d$type)
        TRUE
      }, error = function(e) conditionMessage(e))
      if (!isTRUE(ok)) stop(where, ": args: ", a, ": type: ", ok, call. = FALSE)
    }
    if (is.null(d$description) && !is.null(params[[a]])) d$description <- params[[a]]
    args[[a]] <- d
  }
  # (an argument the YAML does not type: its @param as its description)
  for (a in setdiff(intersect(names(params), formal), c(names(args), .schema_data_args))) {
    args[[a]] <- list(description = params[[a]])
  }
  y$args <- args
  y$package <- pkg
  .schema_formals_fields(y, fo)
}

# ---- the installed route ------------------------------------------------------

# The functions of an installed package: each Rd with a \section{tflspec},
# its formals from the namespace
.series_fns_from_installed <- function(pkg, series, fn) {
  db <- tryCatch(tools::Rd_db(pkg), error = function(e) list())
  ents <- list()
  undefined <- character()
  ns <- asNamespace(pkg)
  for (rdn in names(db)) {
    one <- .series_fn_from_rd(db[[rdn]], pkg, ns, sprintf("%s: series \"%s\": %s (%s)",
                                                         fn, series, rdn, pkg))
    if (is.null(one)) next
    if (is.null(one$entry)) undefined <- c(undefined, one$name) else
      ents[[paste0(pkg, "::", one$name)]] <- one$entry
  }
  structure(ents, undefined = undefined)
}

# One Rd (tools::parse_Rd()): its \name's function's entry from its
# \section{tflspec} (the text of its preformatted block) and \arguments;
# NULL when it documents no function of `ns`; list(name, entry = NULL) for
# a function with no tflspec section
.series_fn_from_rd <- function(rd, pkg, ns, where) {
  tag <- function(x) attr(x, "Rd_tag") %||% ""
  txt <- function(x) paste(unlist(lapply(x, function(e) if (is.list(e)) txt(e) else as.character(e))),
                           collapse = "")
  nm <- trimws(txt(Filter(function(e) tag(e) == "\\name", rd)))
  f <- get0(nm, envir = ns, inherits = FALSE)
  if (!is.function(f)) return(NULL)
  sec <- Filter(function(e) tag(e) == "\\section" && identical(trimws(txt(e[[1L]])), "tflspec"), rd)
  if (!length(sec)) return(list(name = nm, entry = NULL))
  body <- sec[[1L]][[2L]]
  pre <- Filter(function(e) tag(e) == "\\preformatted", body)
  if (!length(pre)) {
    stop(where, ": its tflspec section holds a ```yaml block (the function's definition).",
         call. = FALSE)
  }
  y <- .series_fn_yaml(strsplit(txt(pre[[1L]]), "\n", fixed = TRUE)[[1L]], where)
  params <- list()
  for (a in Filter(function(e) tag(e) == "\\arguments", rd)) {
    for (it in Filter(function(e) tag(e) == "\\item", a)) {
      d <- trimws(gsub("\\s+", " ", txt(it[[2L]])))
      for (p in trimws(strsplit(txt(it[[1L]]), ",", fixed = TRUE)[[1L]])) params[[p]] <- d
    }
  }
  params <- if (length(params)) unlist(params) else character()
  list(name = nm, entry = .series_fn_entry(y, formals(f), params, pkg, nm, where))
}

# ---- an analysis row's keys ---------------------------------------------------

# What the main keys of an analysis row do, for the stop below
.ard_row_key_does <- c(
  conditions = "it makes the item run once for each condition row",
  post = "it is the post-processing steps",
  missing_row = "it adds a row for each variable's missing values",
  missing_label = "it labels the missing row",
  statistics = "it keeps the statistics of the result",
  overall = "it binds the same call without `by` as the Total column",
  formats = "it sets the formats of the result")

# An analysis row whose `method:` is a series function (the context's
# series_fns) and that writes, at its top level, a key tflspec reads itself
# (.ard_row_keys_own) which is also a formal of that function stops (#1103):
# the key never reaches the function; `args:` does.  `a`: the row's map
# (`id`, `method`, its keys); a method that is no series function is
# untouched
.series_row_keys_check <- function(a, output_id = NULL) {
  m <- a$method
  if (!is.character(m) || length(m) != 1L || is.na(m)) return(invisible())
  ent <- tryCatch(.series_fn_entry_in_context(m), error = function(e) NULL)
  if (is.null(ent)) return(invisible())
  # (`id` and `method` are on every row: not a trap)
  hit <- intersect(intersect(names(a), setdiff(.ard_row_keys_own, c("id", "method"))), ent$formals)
  if (!length(hit)) return(invisible())
  k <- hit[[1L]]
  fn <- sub("^.*::", "", m)
  does <- if (k %in% names(.ard_row_key_does)) .ard_row_key_does[[k]] else "a key of the analysis row"
  .ard_stop(sprintf(paste0("%s: analysis row %s: `%s` is read by tflspec itself (%s) and never ",
                           "reaches %s(); to give it to %s(), write it under `args:`."),
                    if (is.null(output_id)) "report ?" else paste("report", output_id),
                    a$id %||% "?", k, does, fn, fn))
}

# The check on a row of the analyses sheet, in the series scope of its
# report: the functions `x` holds by report (attribute "series_fns_by", a
# study's), else the scope the caller set (a report's program).  The row's
# keys the sheet gives a value; its `args` cell is not one of them.
.series_row_check_in <- function(x, r) {
  by <- attr(x, "series_fns_by")
  fns <- if (!is.null(by) && isTRUE(r$output_id %in% names(by))) by[[r$output_id]] else
    .series_fns_scope()
  if (is.null(fns)) return(invisible())
  given <- function(v) !is.null(v) && length(v) > 0L &&
    !(is.list(v) && length(v) == 1L && !NROW(v[[1L]])) &&
    !(is.atomic(v) && all(is.na(v)))
  keys <- names(r)[vapply(names(r), function(k) given(r[[k]]), NA)]
  a <- c(list(id = r$analysis_id, method = r$method), as.list(r)[setdiff(keys, c("id", "method"))])
  .with_series_fns_value(fns, .series_row_keys_check(a, r$output_id))
}

# Each report's series functions, by report id (NULL ones left out): its
# template's series', from the study's copy
.series_fns_by_output <- function(study) {
  outs <- tryCatch(tfl_read_outputs(study$dir, skip_bad = TRUE), error = function(e) list())
  fns <- lapply(outs, function(o) tryCatch(.series_fns_for(o, .series_study_dir(study)),
                                           error = function(e) NULL))
  fns[!vapply(fns, is.null, NA)]
}

# The error rows of tfl_check_spec() for the study's series copies' R/ files:
# one for each wrong file, whether or not a report uses it; and one for a
# series copy that does not read at all (its series.yml), which the report
# checks pass over as "no functions"
.series_fn_check_rows <- function(study_dir) {
  rows <- .check_rows()
  root <- if (is.character(study_dir) && length(study_dir) == 1L && !is.na(study_dir)) .study_series_root(study_dir)
  if (is.null(root) || !dir.exists(root)) return(rows)
  for (f in sort(list.files(root, "^series[.]yml$", recursive = TRUE, full.names = TRUE))) {
    nm <- basename(dirname(f))
    s <- tryCatch(tfl_series_read(nm, dir = root), error = function(e) e)
    if (inherits(s, "error")) {
      rows <- rbind(rows, .check_rows(output_id = NA_character_, part = "file",
                                      item = paste0("series/", nm, "/series.yml"), level = "error",
                                      message = .ai_one_line(conditionMessage(s))))
      next
    }
    w <- attr(s$functions, "wrong")
    for (k in names(w)) {
      rows <- rbind(rows, .check_rows(output_id = NA_character_, part = "file",
                                      item = sprintf("series/%s/R/%s.R", nm, k), level = "error",
                                      message = .ai_one_line(w[[k]])))
    }
  }
  rows
}

# ---- names --------------------------------------------------------------------

# A series function named as one of tflspec's dictionary or exports stops
# ("rename it"): a name is one function wherever it is looked up
.series_fns_clash <- function(fns, series) {
  own <- c(names(.schema_all(figure = FALSE)), getNamespaceExports("tflspec"))
  nms <- c(sub("^.*::", "", names(fns)), attr(fns, "undefined"))
  bad <- intersect(nms, own)
  if (length(bad)) {
    stop("series \"", series, "\": its function ", paste0("`", bad, "()`", collapse = ", "),
         " has the name of one of tflspec's functions; rename it.", call. = FALSE)
  }
  invisible(fns)
}

# Two series a study loads that define one function name with different texts
# stop, naming both: a study loads one function of a name.  A company's copy
# of a series has the same files under a package name of its own: the same
# text (R/<function>.R, one function a file) is one function.  (`series`:
# tfl_series_read() results)
.series_fns_unique <- function(series) {
  # (the function's text; its package's name when the package has it)
  text_of <- function(s, n) {
    f <- .series_fns_files(.series_fns_dir(s$path))
    f <- f[sub("[.][Rr]$", "", basename(f)) == n]
    if (length(f)) list(readLines(f[[1L]], encoding = "UTF-8", warn = FALSE)) else s$package
  }
  seen <- list()
  for (s in series) {
    nms <- c(sub("^.*::", "", names(s$functions)), attr(s$functions, "undefined"))
    for (n in nms) {
      was <- seen[[n]]
      if (is.null(was)) {
        seen[[n]] <- s
      } else if (!identical(text_of(was, n), text_of(s, n))) {
        stop(structure(class = c("tflspec_series_differ", "error", "condition"), list(call = NULL, message = paste0(
          "Two series define `", n, "()`: package ", was$package, " and package ", s$package,
          " (series ", was$name, " and ", s$name, ", R/", n, ".R), not with the same text; a study ",
          "loads one function of a name: keep the file the same in both series, rename one, or ",
          "keep one series in the study."))))
      }
    }
  }
  invisible(series)
}

# ---- the scope: a report's own series -------------------------------------------

# The series a report's template is of (attr "template", `<series>/<name>`),
# or NULL
.output_tpl_series <- function(output) {
  tp <- attr(output, "template")
  if (is.list(tp)) tp <- tp$name
  if (is.null(tp) && is.list(output) && is.list(output$template)) tp <- output$template$name
  tp <- tryCatch(.tpl_name_in(tp), error = function(e) NULL)
  if (is.character(tp) && length(tp) == 1L && grepl("/", tp, fixed = TRUE)) sub("/.*$", "", tp)
}

#' Evaluate code with a report's series functions in scope
#'
#' A series may bring R functions of its own (its `R/` folder, or the
#' installed package its `series.yml` names), each with a definition in its
#' roxygen `@section tflspec:`.  They are in the function
#' dictionary only for the reports of a template of that series:
#' `tfl_schema()`, `tfl_arg_defs()`, `tfl_schema_check()` and the code
#' writers see them inside this scope.  A tool that shows or checks a
#' report's cards (an app's card editor) evaluates its calls in it.
#'
#' @param output A report (`tfl_output()`, or as `tfl_resolve_output()`
#'   gives it, which keeps the functions it was resolved with).  Its
#'   template's series (`template: name: <series>/<name>`) gives the
#'   functions; a report with no template, or of a series with none, has
#'   none.
#' @param code The code to evaluate, as it is written (evaluated lazily,
#'   once, in the caller's frame).
#' @param study The study (as `tfl_read_study_spec()` gives it, or its
#'   folder): its copy of the series is read.  `NULL`: the series'
#'   search folders (`tfl_series_dir()`).
#' @return The value of `code`.
#' @examples
#' # a fictional series with one function in its R/ folder
#' d <- tempfile("series")
#' dir.create(file.path(d, "demo_v1", "R"), recursive = TRUE)
#' writeLines(c("name: demo_v1", "package: demoseries"),
#'            file.path(d, "demo_v1", "series.yml"))
#' writeLines(c(
#'   "#' Curves of a fictional series",
#'   "#' @param data The rows drawn.",
#'   "#' @param strata The grouping variable.",
#'   "#' @param linewidth The curves' line width.",
#'   "#' @section tflspec:",
#'   "#' ```yaml",
#'   "#' description: \"Curves of the rows by a group.\"",
#'   "#' figure: plot",
#'   "#' stage: mapping",
#'   "#' args:",
#'   "#'   strata: {type: column}",
#'   "#' ```",
#'   "demo_curves <- function(data, strata, linewidth = 0.5) NULL"),
#'   file.path(d, "demo_v1", "R", "demo_curves.R"))
#' old <- options(tflspec.series_dir = d)
#' o <- tfl_output("F-1", "figure", template = list(name = "demo_v1/demo_fig"))
#' tfl_schema("demo_curves")                       # NULL: out of scope
#' tfl_with_series_fns(o, tfl_schema("demo_curves")$package)
#' tfl_with_series_fns(o, tfl_arg_defs(fn = "demo_curves"))[, c("name", "type")]
#' options(old)
#' @seealso [tfl_series_read()], [tfl_schema()]
#' @keywords internal
#' @export
tfl_with_series_fns <- function(output, code, study = NULL) {
  .with_series_fns(output, code, study_dir = .series_study_dir(study))
}

# `expr` with the code-context entry `series_fns` set to the functions of
# `output`'s template's series (none for a report with no template, or of a
# series with none), and back afterwards.  `study_dir`: where the study's
# copy of the series is.
.with_series_fns <- function(output, expr, study_dir = NULL) {
  .with_series_fns_value(.series_fns_for(output, study_dir), expr)
}

# a report's series functions: those its resolve kept (attr "series_fns"),
# else its template's series' read from the study's copy (`study_dir`) or
# the search folders; NULL for none
.series_fns_for <- function(output, study_dir = NULL) {
  kept <- attr(output, "series_fns")
  if (!is.null(kept)) return(kept)
  s <- .output_tpl_series(output)
  if (!is.null(s)) .series_fns_of(s, study_dir)
}

# the code-context entry `series_fns` as it is; with `fns`, set to it (a
# loop over reports sets each report's in its own step, then the one it
# had back)
.series_fns_scope <- function(fns) {
  if (missing(fns)) return(.ctx("series_fns"))
  .ctx_set(list(series_fns = fns))
  invisible(fns)
}

.with_series_fns_value <- function(fns, expr) {
  old <- .ctx_set(list(series_fns = fns))
  on.exit(.ctx_set(old), add = TRUE)
  expr
}

# a series' functions as the context holds them; NULL when it has none or
# is not found
.series_fns_of <- function(series, study_dir = NULL) {
  dir <- if (is.character(study_dir) && length(study_dir) == 1L && !is.na(study_dir)) {
    .study_series_root(study_dir)
  }
  s <- tryCatch(tfl_series_read(series, dir = dir), error = function(e) NULL)
  if (is.null(s) || (!length(s$functions) && !length(attr(s$functions, "undefined")))) return(NULL)
  s$functions
}

# A name's entry among the context's series functions (`fn` bare or
# `pkg::fn`); NULL when none.  A function of the series with no definition
# stops.
.series_fn_entry_in_context <- function(fn) {
  fns <- .ctx("series_fns")
  if (is.null(fns)) return(NULL)
  nm <- .schema_fn_name(fn)
  hit <- if (grepl("::", fn, fixed = TRUE)) fns[[fn]] else {
    k <- names(fns)[sub("^.*::", "", names(fns)) == nm]
    if (length(k)) fns[[k[[1L]]]]
  }
  if (is.null(hit) && nm %in% names(attr(fns, "wrong"))) {
    stop(attr(fns, "wrong")[[nm]], call. = FALSE)
  }
  if (is.null(hit) && nm %in% attr(fns, "undefined")) {
    stop("`", nm, "()` has no function definition (no `@section tflspec:` in its roxygen ",
         "comments): a card calls a series function its definition says how to.", call. = FALSE)
  }
  hit
}

# ---- the study's setup: loading the series' functions ---------------------------

# The series study_setup.R loads (tfl_setup_program()'s `series_fns`): each
# list(series, package, source: TRUE when the study's copy has R/); two
# series with a function of one name stop
.setup_series_fns <- function(series_fns, study, fn) {
  dir <- if (inherits(study, "tfl_study_spec")) study$dir
  root <- if (is.character(dir) && length(dir) == 1L && !is.na(dir)) .study_series_root(dir)
  if (!is.null(series_fns) && (!is.character(series_fns) || anyNA(series_fns))) {
    stop(fn, ": `series_fns` is the names of the study's series copies, or NULL.", call. = FALSE)
  }
  if (is.null(series_fns)) {
    if (is.null(root) || !dir.exists(root)) return(list())
    series_fns <- sort(basename(dirname(list.files(root, "^series[.]yml$", recursive = TRUE,
                                                    full.names = TRUE))))
  }
  if (!length(series_fns)) return(list())
  if (is.null(root)) {
    stop(fn, ": `series_fns` names the study's series copies; give `study` (its folder).",
         call. = FALSE)
  }
  read <- lapply(series_fns, function(s) {
    path <- file.path(root, s)
    if (!file.exists(.series_spec_file(path))) {
      stop(fn, ": the study has no copy of series \"", s, "\" (", path, ").", call. = FALSE)
    }
    .series_read_at(path, s, fn)
  })
  read <- Filter(function(s) !is.null(s$package), read)
  .series_fns_unique(read)
  lapply(read, function(s) {
    has_r <- length(.series_fns_files(file.path(s$path, "R"))) > 0L
    if (!has_r) .setup_series_r_missing(s, dir, fn)
    list(series = s$name, package = s$package, source = has_r)
  })
}

# A study copy with no R/ loads its series' functions from the installed
# package (library()).  That holds only when the series' source has no R/
# either (an installed package's series).  When the source has R/, the copy
# was made before the series had it (or lost it): stop, and say to copy the
# series again, not attach a package that may not exist.
.setup_series_r_missing <- function(s, study_dir, fn) {
  src <- .series_find(s$name)
  if (is.null(src) || !length(.series_fns_files(file.path(src$path, "R")))) return(invisible())
  stop(fn, ": the study's copy of series ", s$name, " has no R/ folder, but its source (",
       src$path, ") has its functions there; ", .study_series_copy_hint(study_dir, s$name), ".",
       call. = FALSE)
}

# a study copy's R/ folder as the programs write it (through path_spec)
.setup_series_r_dir <- function(s) {
  sprintf("file.path(path_spec, \"series\", %s, \"R\")", q(s$series))
}

# study_setup.R's block that loads the series' functions: a source() loop
# for a copy with R/, library(<package>) for one without
.setup_series_fns_lines <- function(sfns) {
  if (!length(sfns)) return(character())
  c("# ---- the series' own functions (the reports' templates call them by name)",
    unlist(lapply(sfns, function(s) {
      if (isTRUE(s$source)) {
        c(sprintf("# %s (package %s): the study's copy of its R/", s$series, s$package),
          sprintf("for (.tfl_f in sort(list.files(%s, \"[.][Rr]$\", full.names = TRUE))) {",
                  .setup_series_r_dir(s)),
          "  source(.tfl_f, local = environment())",
          "}")
      } else {
        c(sprintf("# %s: its package, installed", s$series),
          sprintf("library(%s)", s$package))
      }
    })),
    "")
}

# a study's folder from what a maker is given as `study`: a study's spec
# (its `dir`) or the folder itself; NULL otherwise
.series_study_dir <- function(study) {
  if (is.character(study) && length(study) == 1L && !is.na(study)) return(study)
  if (is.list(study) && is.character(study$dir) && length(study$dir) == 1L) study$dir
}

# The ARD's run in a session (.ard_build()): every series copy of the study
# that has R/ defines its functions in `env`, as study_setup.R does (its
# default, every copy); a definition that is not a study's adds nothing
.ard_series_fns_eval <- function(spec, env) {
  dir <- .series_study_dir(spec)
  if (is.null(dir)) return(invisible(env))
  root <- .study_series_root(dir)
  if (!dir.exists(root)) return(invisible(env))
  series <- sort(basename(dirname(list.files(root, "^series[.]yml$", recursive = TRUE, full.names = TRUE))))
  files <- unlist(lapply(series, function(s) .series_fns_files(.series_fns_dir(file.path(root, s)))))
  if (!length(files)) return(invisible(env))
  if (length(series) > 1L) {
    .series_fns_unique(lapply(series, function(s) .series_read_at(file.path(root, s), s, "the ARD's run")))
  }
  # (the setup's helpers they call -- missing_level() ... -- all of them, as
  # study_setup.R has them: the ARD's code carries only the ones it calls)
  eval(parse(text = tfl_helpers_code(), encoding = "UTF-8"), envir = env)
  for (f in files) sys.source(f, env, keep.source = FALSE)
  invisible(env)
}
