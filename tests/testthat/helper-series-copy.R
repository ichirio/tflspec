# Test-only: a study's own copy of a series, in the layout tflspec reads
#
#   <study>/spec/series/<series>/series.yml
#   <study>/spec/series/<series>/templates/<name>.yml
#
# Making the copy is tflplanner's work (tflplanner::tfl_copy_templates()); the
# tests here only need a study that has one.  This writes no copied.yml,
# because tflspec never reads it.  A file the study has already is kept.

# the template ids "<series>/<name>" the report SPECs of a study name
# (`template: {name: s/t}` anywhere in <spec>/outputs/**.yml)
used_series_templates <- function(study_dir) {
  spec <- dirname(tflspec:::.study_series_root(study_dir))
  files <- list.files(file.path(spec, "outputs"), "[.]yml$", recursive = TRUE, full.names = TRUE)
  found <- character()
  walk <- function(v) {
    if (!is.list(v)) return(invisible())
    tp <- if (!is.null(names(v)) && "template" %in% names(v)) v[["template"]]
    if (is.list(tp) && is.character(tp$name) && length(tp$name) == 1L &&
        grepl("^[^/]+/[^/]+$", tp$name)) {
      found <<- c(found, tp$name)
    }
    for (e in v) walk(e)
    invisible()
  }
  for (f in files) walk(tflspec:::.series_read_yaml(f))
  unique(found)
}

# Copies series.yml (once) and templates into the study.
#   templates  ids "<series>/<name>"; NULL: the ones the reports name (none
#              when `series` is given)
#   series     series names copied whole, every template of each
#   dir        a folder of series, looked in first, as tfl_series_dir() does
# Gives, invisibly, the copied template ids.
copy_series_templates <- function(study_dir, templates = NULL, dir = NULL, series = NULL) {
  root <- tflspec:::.study_series_root(study_dir)
  if (is.null(templates) && is.null(series)) templates <- used_series_templates(study_dir)
  ids <- as.character(templates)
  for (s in series) {
    from <- tfl_series_dir(s, dir)
    ids <- c(ids, paste0(s, "/", sub("[.]yml$", "", list.files(file.path(from, "templates"), "[.]yml$"))))
  }
  ids <- unique(ids)
  for (s in unique(c(series, sub("/.*$", "", ids)))) {
    from <- tfl_series_dir(s, dir)
    to <- file.path(root, s)
    dir.create(file.path(to, "templates"), recursive = TRUE, showWarnings = FALSE)
    if (!file.exists(file.path(to, "series.yml"))) {
      stopifnot(file.copy(file.path(from, "series.yml"), file.path(to, "series.yml")))
    }
  }
  # (each template with the definitions it extends: its chain is read in
  # the study's copy, the series closed)
  todo <- ids
  while (length(todo)) {
    id <- todo[[1L]]
    todo <- todo[-1L]
    s <- sub("/.*$", "", id)
    f <- paste0(sub("^.*/", "", id), ".yml")
    src <- file.path(tfl_series_dir(s, dir), "templates", f)
    stopifnot(file.exists(src))
    dest <- file.path(root, s, "templates", f)
    if (!file.exists(dest)) stopifnot(file.copy(src, dest))
    p <- sub("^extends:[ ]*", "", grep("^extends:", readLines(src, warn = FALSE), value = TRUE))
    if (length(p)) todo <- c(todo, paste0(s, "/", trimws(p[1L])))
  }
  invisible(ids)
}

# Sets values in the `values:` block of the study's copy of a series (a NULL
# removes the key); the rest of the file stays as it is.
set_series_values <- function(study_dir, series, values) {
  f <- file.path(tflspec:::.study_series_root(study_dir), series, "series.yml")
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  at <- grep("^values:", lines)[[1L]]
  top <- which(grepl("^[^[:space:]#]", lines) & seq_along(lines) > at)
  end <- if (length(top)) top[[1L]] - 1L else length(lines)
  cur <- yaml::yaml.load(paste(lines, collapse = "\n"),
                         handlers = tflspec:::.yaml_handlers())$values
  if (is.null(cur)) cur <- list()
  for (k in names(values)) cur[k] <- list(values[[k]])
  cur <- cur[!vapply(cur, is.null, NA)]
  block <- if (length(cur)) c("values:", paste0("  ", strsplit(
    sub("\n$", "", yaml::as.yaml(cur, handlers = list(logical = yaml::verbatim_logical))), "\n")[[1L]])) else "values: {}"
  writeLines(c(lines[seq_len(at - 1L)], block, if (end < length(lines)) lines[(end + 1L):length(lines)]),
             f, useBytes = TRUE)
  invisible(f)
}

# (a test helper: the copy of a series is edited by hand, as a user does)
# Cards a style holds, each modifier with its `id:` (a report's card of the
# same id replaces it: R/tpl_chain.R .cards_over()): its function without
# `plan_`, `_2` ... for a second; a creator takes none
series_card_ids <- function(items) {
  creators <- tflspec:::.tpl_creators()
  seen <- character()
  lapply(items, function(it) {
    if (it$fn %in% creators || !is.null(it[["id"]])) return(it)
    base <- sub("^plan_", "", it$fn)
    k <- sum(seen == base) + 1L
    seen <<- c(seen, base)
    it$id <- if (k == 1L) base else paste0(base, "_", k)
    it
  })
}

# Sets the top-level `key` of the study's copy of a style
# (`<to>/spec/series/<series>/templates/<style>.yml`) to `value`, the rest
# of the file as it is; the file's path, written.  A style the copy has
# not got stops: the copy is tflplanner's (tfl_copy_templates())
series_style_put <- function(to, series, style, key, value) {
  f <- file.path(tflspec:::.study_series_root(to), series, "templates", paste0(style, ".yml"))
  if (!file.exists(f)) {
    stop(sprintf("the study's copy of %s has no %s (%s)", series, style, f), call. = FALSE)
  }
  lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
  at <- grep(paste0("^", key, ":"), lines)
  block <- strsplit(sub("\n$", "", yaml::as.yaml(stats::setNames(list(value), key),
                                                  indent.mapping.sequence = TRUE,
                                                  handlers = tflspec:::.yaml_out_handlers())), "\n")[[1L]]
  if (length(at)) {
    at <- at[[1L]]
    top <- which(grepl("^[^[:space:]#]", lines) & seq_along(lines) > at)
    end <- if (length(top)) top[[1L]] - 1L else length(lines)
    # (a comment above the next key stays with it)
    while (end > at && grepl("^(#|[[:space:]]*$)", lines[end])) end <- end - 1L
    lines <- c(lines[seq_len(at - 1L)], block, if (end < length(lines)) lines[(end + 1L):length(lines)])
  } else {
    lines <- c(lines, block)
  }
  writeLines(enc2utf8(lines), f, useBytes = TRUE)
  f
}
