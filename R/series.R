# Series: versioned folders of template SPECs (tflspec_v1, acme_v1, ...).
#
#   <series>/series.yml            name, label, released, needs, fixes, values,
#                                  descriptions (a value key's meaning, for a screen)
#   <series>/templates/<name>.yml  the templates (`!series K` reads values:)
#
# These folders are the sources.  A study copies the whole series (one or
# more; canon 11-24, 12-04) into <study>/spec/series/<series>/ (R/study_templates.R,
# tflplanner::tfl_copy_templates()) and reads only its copy; it changes a value in its
# copy's values:.  A report SPEC names a template as
# `template: name: <series>/<template>`.
#
# Tags (the handlers below, added to .yaml_handlers()):
#   !series K   values[[K]] of the series.yml read (the study's copy)
#   !study K    study.yml at key path K (dotted, from the top: settings.formats);
#               unset if missing.  figure_style.K: the study's figure style
#               (defaults.yml figure_style:) over tflspec's built-in one
#   !study {key: K, fallback: V}
#               the same, but a study without K gives V (a value, or a
#               `!series K2`): first the study, else the fallback
#   !fixed v    v, marked fixed: a later layer cannot override it
#   !unset      tfl_unset()

.series_name_re <- "^[a-z][a-z0-9_]*$"

.series_check_name <- function(series, fn) {
  if (!is.character(series) || length(series) != 1L || is.na(series) ||
      !grepl(.series_name_re, series)) {
    shown <- if (is.character(series) && length(series) == 1L) series else deparse(series)[1L]
    stop(fn, ": series \"", shown, "\" is not a series name (lower-case letters, digits and _, ",
         "starting with a letter).", call. = FALSE)
  }
  invisible(series)
}

# The folders a series is looked for in, in order, and where each is from:
# `dir` ("dir"), the option tflspec.series_dir ("option"; tflplanner sets it
# to its home's standards/series, and a program's making to its context's
# `series_dir`), the series of the company packages the option
# tflspec.series_packages names ("company": each package's inst/series), then
# tflspec's own ("package").  tflspec reads no home (PRINCIPLES 1.43): the
# workflow tells it its folders.
.series_search <- function(dir = NULL) {
  dir <- as.character(unlist(dir))
  opt <- as.character(unlist(.ctx("series_dir")))
  pkg <- .series_package_dirs()
  list(dirs = c(dir, opt, pkg, .series_installed_dir("tflspec")),
       source = c(rep("dir", length(dir)), rep("option", length(opt)),
                  rep("company", length(pkg)), "package"))
}
.series_search_dirs <- function(dir = NULL) .series_search(dir)$dirs

# The series folders of the company packages named in the option
# tflspec.series_packages (a package's inst/series, installed; one not
# installed, or with no series folder, adds none).  A company package
# names itself in its .onLoad():
#   options(tflspec.series_packages = union(getOption("tflspec.series_packages"), pkgname))
.series_package_dirs <- function() {
  pk <- as.character(unlist(getOption("tflspec.series_packages")))
  d <- vapply(pk, .series_installed_dir, "", USE.NAMES = FALSE)
  d[nzchar(d)]
}

# A package's inst/series as installed ("" when none), looked up once per
# package and library path: system.file() searches the libraries each time,
# and a screen asks for a series' folder thousands of times
.series_dir_memo <- new.env(parent = emptyenv())
.series_installed_dir <- function(pkg) {
  key <- paste(c(pkg, .libPaths()), collapse = "\r")
  d <- .series_dir_memo[[key]]
  if (is.null(d) || (nzchar(d) && !dir.exists(d))) {
    d <- system.file("series", package = pkg)
    assign(key, d, envir = .series_dir_memo)
  }
  d
}

#' Series of templates
#'
#' A series is a versioned folder of template SPECs (`tflspec_v1`,
#' `acme_v1`, ...): `series.yml` (`name`, `label`, `released`, `needs`,
#' `fixes`, the values its templates read with `!series K` under `values:`,
#' and, optionally, what each value means under `descriptions:` (a value's
#' key and one line of English, for a screen that shows the values) -- and
#' `templates/<name>.yml`.  A report SPEC
#' names a template as `template: name: tflspec_v1/t_summary`.  `needs:` lists
#' the packages the series needs, as a DESCRIPTION file writes them
#' (`[tflspec (>= 0.1.0), cardx]`); a report of the series stops when one is
#' not installed, or is another version.
#'
#' These folders are the sources (the company's and tflspec's own).  A
#' study does not read them: it copies the `series.yml` and the templates
#' its reports use into `<study>/spec/series/<series>/`
#' (`tflplanner::tfl_copy_templates()`) and reads its copy, and it changes a value in
#' its copy's `values:` (`tflplanner::tfl_series_values_set()`).
#'
#' A template's default may read the study first (`!study {key: ...,
#' fallback: !series ...}`).  A series's `values:` hold no `!study` (the
#' series is the study's fallback).  A template's styles are definitions of
#' the series it extends, a page style and a look
#' (`extends: [page_standard, style_table]`; in `tflspec_v1` the
#' page styles `page_standard`, `page_small` and the looks `style_table`,
#' `style_figure`).
#'
#' `tfl_series_dir()` finds the source folder of a series.  It looks in `dir`, then
#' `getOption("tflspec.series_dir")` (tflplanner sets it to its home's
#' `standards/series`), then the `series/` folder of each company package
#' that `getOption("tflspec.series_packages")` names (a company package
#' adds its name in its `.onLoad()`), then the series that come with
#' tflspec (`system.file("series", package = "tflspec")`); the first folder
#' that holds `<series>/series.yml` wins.  A series that another installed
#' package holds is in [tfl_series_list()]; give the folder above its `path`
#' as `dir`.  tflspec reads no home folder of
#' its own.  `tfl_series_read()` reads its `series.yml`.
#'
#' A series folder is an R package's source: its own R functions, which
#' its templates' cards call, are in `R/` beside `series.yml` (`../R` when
#' `series.yml` is in a package's `inst/`; a study's copy keeps `R/` in
#' `spec/series/<series>/R/`), one function a file, the file named after
#' it.  A function is defined in its roxygen comments: a
#' `@section tflspec:` holding a ```` ```yaml ```` block, an entry of the
#' function dictionary ([tfl_schema()]'s keys: `label`, `stage`, `args`
#' with each argument's `type` ...); its arguments' names and defaults are
#' its formals, an argument's description its `@param`.  The file is
#' parsed, never run.  A series with R functions says its package in
#' `series.yml`, `package: <name>` (a package source's `DESCRIPTION` says
#' the same); without `R/`, the definitions come from that package
#' installed (its help's `tflspec` section).  A template sees its own
#' series' functions only; a function named as one of tflspec's stops
#' ("rename it").  A program calls them by their names; the study's
#' `study_setup.R` loads them ([tfl_setup_program()]).
#'
#' @param series The series's name: lower-case letters, digits and `_`,
#'   starting with a letter.
#' @param dir A folder (or folders) of series, looked in first; `NULL` for
#'   the default search only.
#' @return `tfl_series_dir()`: the folder of the series (stops if none has
#'   it).  `tfl_series_read()`: a list of class `tfl_series` -- `name`,
#'   `label`, `released`, `needs` (a data frame: `package`, `op`, `version`),
#'   `fixes`, `values` (a named list),
#'   `descriptions` (a named character vector, a value's key to its meaning;
#'   empty if the series has none), `package` (its R package's name, or
#'   `NULL`), `functions` (its R functions' dictionary entries, by
#'   `package::function`; empty if it has none), `r_dir` (the `R/` folder
#'   they were read from, or `NA`: none, or the installed package's), `styles` (its page sets by name, each
#'   the set's page; empty if it has none), `path`
#'   (the series's folder) and `file` (its `series.yml`).
#' @seealso [tfl_series_list()], `tflplanner::tfl_copy_templates()`
#' @examples
#' d <- tempfile("series")
#' dir.create(file.path(d, "demo_v1"), recursive = TRUE)
#' writeLines(c("name: demo_v1", "label: Demo", "values:", "  max_rows: 30",
#'              "descriptions:", "  max_rows: The most rows a page holds."),
#'            file.path(d, "demo_v1", "series.yml"))
#' tfl_series_dir("demo_v1", dir = d)
#' tfl_series_read("demo_v1", dir = d)$values
#' tfl_series_read("demo_v1", dir = d)$descriptions
#' unlink(d, recursive = TRUE)
#' @export
tfl_series_dir <- function(series, dir = NULL) {
  .series_check_name(series, "tfl_series_dir()")
  hit <- .series_find(series, dir)
  if (!is.null(hit)) return(hit$path)
  dirs <- .series_search_dirs(dir)
  dirs <- dirs[nzchar(dirs)]
  stop("tfl_series_dir(): no series \"", series, "\" (no ", series, "/series.yml in ",
       if (length(dirs)) paste(dirs, collapse = ", ") else "any folder", ").", call. = FALSE)
}

# The source folder of a series and where it is from: list(path, source)
# with source "dir", "option", "company" or "package"; NULL when none has it.
.series_find <- function(series, dir = NULL) {
  s <- .series_search(dir)
  src <- s$source
  dirs <- s$dirs
  for (i in seq_along(dirs)) {
    d <- dirs[[i]]
    if (!nzchar(d)) next
    if (file.exists(.series_spec_file(file.path(d, series)))) {
      return(list(path = normalizePath(file.path(d, series), winslash = "/", mustWork = TRUE),
                  source = src[[i]]))
    }
  }
  NULL
}

#' @rdname tfl_series_dir
#' @export
tfl_series_read <- function(series, dir = NULL) {
  .series_check_name(series, "tfl_series_read()")
  .series_read_at(tfl_series_dir(series, dir = dir), series, "tfl_series_read()")
}

# a series's series.yml read from the folder `path` (a source's, or a
# study's copy), as tfl_series_read() gives it
.series_read_at <- function(path, series, fn) {
  # (once a call, R/call_once.R: each report's resolve read its series; in a
  # pass over reports one at a time, tfl_check_findings(), once for the
  # session while series.yml's text is the same)
  read <- function() .once("series", list(path, series, fn), function() .series_read_at_now(path, series, fn))
  if (!isTRUE(.yaml_kept$on)) return(read())
  file <- .series_spec_file(path)
  key <- paste("series", path, series, fn, if (file.exists(file)) unname(tools::md5sum(file)), .yaml_kept$opts)
  v <- .yaml_kept$values[[key]]
  if (!is.null(v)) return(v[[1L]])
  v <- read()
  .yaml_kept$values[[key]] <- list(v)
  v
}
.series_read_at_now <- function(path, series, fn) {
  file <- .series_spec_file(path)
  # (read with the `!study` tag, only to find one in values:; other tags are
  # not read here)
  y <- .yaml_read_file(file, handlers = c(.yaml_handlers(), list(study = .series_study_tag)))
  if (is.null(y)) y <- stats::setNames(list(), character())
  if (!.series_is_map(y)) stop(fn, ": ", file, " is not a map.", call. = FALSE)
  .spec_keys_raise(.series_yml_key_problems(y, file))
  # (a series is named by its series.yml's `name:`: a report's
  # `<series>/<template>` is compared with it, not with the folder's name)
  if (is.null(y$name)) {
    stop(fn, ": series \"", series, "\": its series.yml writes no name: (write name: ", series,
         "; a report's <series>/<template> names the series by it).", call. = FALSE)
  }
  if (!identical(y$name, series)) {
    stop(fn, ": series \"", series, "\": its series.yml says name: ", y$name,
         " (a report's <series>/<template> names the series by its series.yml name:).", call. = FALSE)
  }
  values <- y$values %||% list()
  .series_values_no_study(y, file, fn)
  if (!.series_is_map(values) && length(values)) {
    stop(fn, ": series \"", series, "\": values: is a map ({key: value}).", call. = FALSE)
  }
  docs <- y$descriptions %||% list()
  if (length(docs) && (!.series_is_map(docs) ||
                       !all(vapply(docs, function(d) is.character(d) && length(d) == 1L && !is.na(d),
                                   logical(1))))) {
    stop(fn, ": series \"", series, "\": descriptions: is a map ({key: text}), ",
         "one text a key of values:.", call. = FALSE)
  }
  docs <- if (length(docs)) unlist(docs) else stats::setNames(character(), character())
  styles <- .series_styles_read(y$styles, series, file, fn)
  # its package and R functions (tflspec#1096, R/series_fns.R)
  pkg <- .series_package(y, path, series, file, fn)
  fns <- .series_fns_clash(.series_fns_read(path, pkg, series, fn), series)
  structure(list(name = series, label = y$label, released = y$released,
                 needs = .series_needs(y$needs, series, file, fn),
                 package = pkg, functions = fns,
                 r_dir = .series_r_dir(path, pkg),
                 fixes = y$fixes %||% list(), values = if (length(values)) values else list(),
                 descriptions = docs, styles = styles,
                 path = normalizePath(path, winslash = "/", mustWork = TRUE),
                 file = normalizePath(file, winslash = "/", mustWork = TRUE)),
            class = "tfl_series")
}

# the R/ folder its functions are read from (normalized), NA for none (no
# package, or no folder: the installed package's)
.series_r_dir <- function(path, pkg) {
  d <- if (!is.null(pkg)) .series_fns_dir(path)
  if (is.null(d) || !length(.series_fns_files(d))) return(NA_character_)
  normalizePath(d, winslash = "/", mustWork = TRUE)
}

# A series.yml's `styles:` (`st`) is an old form (plan 21, item 3): a
# style is a definition of the series, templates/<name>.yml, which a
# template extends
.series_styles_read <- function(st, series, file, fn) {
  if (is.null(st)) return(list())
  .old_form_stop("series_styles", sprintf("%s: %s", fn, file))
}

# A series.yml's values: hold no `!study` (the series is the study's fallback).
# `y` is the file read with the `!study` handler (a tfl_study_ref marker).
.series_values_no_study <- function(y, file, fn) {
  found <- function(v) {
    if (inherits(v, "tfl_study_ref")) return(TRUE)
    is.list(v) && any(vapply(v, found, NA))
  }
  vals <- y$values
  if (!is.list(vals)) return(invisible())
  for (k in names(vals)) {
    if (found(vals[[k]])) {
      stop(file, ": values: ", k, ": !study is not allowed in a series's values ",
           "(the series is the study's fallback).", call. = FALSE)
    }
  }
  invisible()
}

#' @export
print.tfl_series <- function(x, ...) {
  cat("<tfl_series> ", x$name, if (!is.null(x$label)) paste0(" (", x$label, ")"), "\n", sep = "")
  cat("  path:   ", x$path, "\n", sep = "")
  cat("  values: ", paste(names(x$values), collapse = ", "), "\n", sep = "")
  invisible(x)
}

.series_is_map <- function(x) is.list(x) && !is.null(names(x)) && all(nzchar(names(x)))

# ---- tags -------------------------------------------------------------------

# .yaml_handlers() and the series tags: !series K, !study K,
# !study {key: K, fallback: V}, !fixed v.
# A tagged value is kept as a marker (a list, so that .yaml_seq() does not
# fold it into a vector); .series_resolve() replaces it.
.series_handlers <- function() {
  c(.yaml_handlers(),
    list(series = function(x) structure(list(key = as.character(x)), class = "tfl_series_ref"),
         study = .series_study_tag,
         fixed = function(x) structure(list(value = .series_fixed_value(x)), class = "tfl_fixed_ref")))
}

# The `!study` tag: a scalar K, or a map {key: K, fallback: V}.  V keeps its
# own tags (the reader has resolved a nested `!series K` into its marker by
# the time it gives the map).  A bad map is not stopped here (yaml::yaml.load()
# catches an error in a handler and goes on): it is a marker with `problem`
# (the message) and an NA key, and stops where it is used (.series_resolve(),
# .series_values_no_study()).
.series_study_tag <- function(x) {
  if (is.list(x)) {
    nms <- names(x)
    bad <- if (is.null(nms)) "<no names>" else setdiff(nms, c("key", "fallback"))
    problem <- NULL
    if (length(bad) || !"key" %in% nms) {
      problem <- paste0("!study {key: K, fallback: V}: the keys are key and fallback; ",
                        if (length(bad)) paste0("not ", paste(bad, collapse = ", ")) else "key is missing",
                        ".")
    } else if (!is.character(x$key) || length(x$key) != 1L || is.na(x$key) || !nzchar(x$key)) {
      problem <- "!study {key: K, fallback: V}: key is a dotted path (text)."
    }
    if (!is.null(problem)) {
      return(structure(list(key = NA_character_, problem = problem), class = "tfl_study_ref"))
    }
    key <- x$key
    out <- list(key = key)
    if ("fallback" %in% nms) out["fallback"] <- list(x$fallback)
    return(structure(out, class = "tfl_study_ref"))
  }
  structure(list(key = as.character(x)), class = "tfl_study_ref")
}

# The value of a `!fixed` tag.  The reader gives a tagged scalar as its
# text (`!fixed 3` is "3"): it is read again as plain YAML.  A sequence is
# folded as .yaml_seq() folds one.
.series_fixed_value <- function(x) {
  if (is.character(x) && length(x) == 1L && is.null(attributes(x))) {
    return(yaml::yaml.load(x, handlers = .yaml_handlers()))
  }
  if (is.list(x) && is.null(names(x))) return(.yaml_seq(x))
  x
}

# a series template (or any file with the series tags) as a plain list
.series_read_yaml <- function(path) {
  .yaml_read_file(path, handlers = .series_handlers())
}

# ---- resolution -------------------------------------------------------------

# Replaces the tagged values of `x` (a parsed YAML value: a list or a vector).
#   series    a tfl_series (the study's copy, or a source's), or a series's name
#   study     the parsed study.yml (a list; `!study` keys start at its top), or NULL
#   template  the template's name, for the messages
#   origin    the origin of an untagged value ("template", or "report" for a
#             report SPEC)
# The result has attribute "origins": a named character vector, by the
# dotted path of each value (a list's element without a name by its
# position), of "report" / "template" / "study" / "series" / "fixed"
# ("series": a `!series K` value, from the series.yml read; "study": a
# `!study` value, or its fallback's origin).  A `!fixed` value also carries attribute "fixed" = TRUE
# and "origin" = "fixed".
.series_resolve <- function(x, series, study = NULL, template = NULL, origin = "template") {
  if (is.character(series)) series <- tfl_series_read(series)
  if (!inherits(series, "tfl_series")) {
    stop(".series_resolve(): `series` is a tfl_series or a series's name.", call. = FALSE)
  }
  # (a function of its arguments alone -- of the series its name, values
  # and file -- kept by them, tflspec#1392: every report of a template
  # resolves the same chain)
  .keep_pure("series_resolve", list(x, series[c("name", "values", "file")], study, template, origin),
             function() .series_resolve_now(x, series, study, template, origin))
}
.series_resolve_now <- function(x, series, study, template, origin) {
  sname <- series$name
  where <- if (is.null(template)) paste0("series ", sname) else paste0("template ", template)
  origins <- character()
  note <- function(path, o) origins[[if (length(path)) paste(path, collapse = ".") else "."]] <<- o
  lookup <- function(key) {
    # (a key is one text: `!series [x, y]` is no key; review 2026-12-06 C, L6)
    if (!is.character(key) || length(key) != 1L || is.na(key) || !nzchar(key)) {
      stop(where, ": !series takes one key (a name of series ", sname, "'s values:), not ",
           if (length(key) == 1L) sQuote(as.character(key), FALSE) else
             paste0(length(key), " values (", paste(key, collapse = ", "), ")"), ".", call. = FALSE)
    }
    if (key %in% names(series$values)) return(series$values[[key]])
    stop(where, ": !series ", key, ": no value ", key, " in series ", sname,
         " (", series$file, " values:).", call. = FALSE)
  }
  walk <- function(v, path, o) {
    if (inherits(v, "tfl_series_ref")) {
      val <- lookup(v$key)
      note(path, "series")
      return(val)
    }
    if (inherits(v, "tfl_study_ref")) {
      if (!is.null(v$problem)) stop(where, ": ", v$problem, call. = FALSE)
      # By what the study has at the key (a dotted path from the top of study.yml):
      #   a step of the path missing, no study, or YAML null (~)
      #                    -> the fallback, walked as any value (so a `!series K`
      #                       resolves and stops when missing); its origin ("series"
      #                       for a `!series`, else `o`).  No fallback: tfl_unset(),
      #                       origin "study".
      #   `!unset`         -> tfl_unset(), origin "study" (the study switched it
      #                       off; the fallback is not used)
      #   any other value  -> the value as it is (FALSE, 0, "" and an empty list
      #                       too), origin "study"
      val <- .series_study_value(study, v$key)
      if (inherits(val, "tfl_absent") || is.null(val)) {
        if ("fallback" %in% names(v)) return(walk(v$fallback, path, o))
        val <- tfl_unset()
      }
      note(path, "study")
      return(val)
    }
    if (inherits(v, "tfl_fixed_ref")) {
      inner <- walk(v$value, path, "fixed")
      # (`!fixed ~`: no value to keep -- R cannot mark a NULL; it was an R error)
      if (is.null(inner)) {
        stop(where, ": !fixed ~ at ", paste(path, collapse = "."), ": !fixed keeps a value; ",
             "write the value, or `!unset` to take it away.", call. = FALSE)
      }
      note(path, "fixed")
      attr(inner, "fixed") <- TRUE
      attr(inner, "origin") <- "fixed"
      return(inner)
    }
    if (is.list(v) && !inherits(v, c("tfl_unset", "tfl_r", "tfl_call"))) {
      if (!length(v)) {
        note(path, o)
        return(v)
      }
      nms <- names(v)
      for (i in seq_along(v)) {
        key <- if (!is.null(nms) && nzchar(nms[[i]])) nms[[i]] else as.character(i)
        r <- walk(v[[i]], c(path, key), o)
        if (is.null(r)) v[i] <- list(NULL) else v[[i]] <- r
      }
      return(v)
    }
    note(path, o)
    v
  }
  out <- walk(x, character(), origin)
  if (is.null(out)) return(out)
  attr(out, "origins") <- origins
  out
}

# study.yml at a dotted key path from its top (settings.formats); a
# `tfl_absent` marker if a step is missing or there is no study (a value of
# NULL is YAML null).  A `figure_style.<key>` (`figure_style.<type>.<key>`)
# is the study's figure style standard -- its defaults.yml `figure_style:`,
# the study's attribute "figure_style" (.tr_study()) -- over tflspec's
# built-in one, read as every template reads it (.tpl_fig_style_read())
.series_study_value <- function(study, key) {
  path <- strsplit(key, ".", fixed = TRUE)[[1L]]
  if (identical(path[1L], "figure_style") && !is.null(study)) {
    v <- .tpl_fig_style_read(path[-1L], list(figure_style = attr(study, "figure_style")))
    return(if (is.null(v)) structure(list(), class = "tfl_absent") else v)
  }
  v <- study
  for (k in path) {
    if (!is.list(v) || !k %in% names(v)) return(structure(list(), class = "tfl_absent"))
    v <- v[[k]]
  }
  v
}

# study.yml `series_settings:` is no longer read: a study changes a series's
# values in its copy of series.yml.  Where each series of it (`ss`) goes:
# the line of its old form (R/spec_old_forms.R, R/spec_keys.R).
# `study_dir` the study folder, or NULL.
.series_settings_instead <- function(ss, study_dir = NULL) {
  where <- if (is.null(study_dir)) "<study>" else study_dir
  sn <- if (.series_is_map(ss)) names(ss) else "<series>"
  to <- vapply(sn, function(s) {
    paste0(s, ": move these values into ", where, "/spec/series/", s,
           "/series.yml values: (tflplanner::tfl_series_values_set()), after tflplanner::tfl_copy_templates()")
  }, "")
  paste0(paste(to, collapse = "; "), ".")
}
