# The ARD each report reads (G4 B): what a run must build before a report
# is made, worked out from the study's SPEC alone, for tflplanner's run and
# for the runner's manifest (`needs`, `unresolved`).

# a report's analyses: its file's, or (a template report) the template's
# with them, as the report resolves -- list(analyses, resolved), `resolved`
# the resolved report when it was resolved here
.reads_analyses <- function(o, st) {
  a <- o$ard$analyses %||% list()
  if (length(a) || is.null(.tpl_spec_of(o))) return(list(analyses = a, resolved = NULL))
  r <- suppressMessages(tfl_resolve_output(o, st))
  list(analyses = r$ard$analyses %||% list(), resolved = r)
}

# a figure's ARD source: kind (none, own, table, import, bad) and the report
# whose ARD it is; `bad`: a value that is none of them (`value`)
.reads_fig_source <- function(o, id, has_own) {
  src <- o$page$report$ard_source
  if (length(src) > 1L) stop("`page: report: ard_source:` is one value.", call. = FALSE)
  src <- if (is.null(src) || !length(src) || is.na(src[[1L]])) "" else trimws(as.character(src[[1L]]))
  if (identical(src, "own")) return(list(kind = "own", id = id))
  if (startsWith(src, "table:") && nzchar(trimws(sub("^table:", "", src)))) {
    return(list(kind = "table", id = trimws(sub("^table:", "", src))))
  }
  if (startsWith(src, "import:") && nzchar(trimws(sub("^import:", "", src)))) return(list(kind = "import"))
  if (nzchar(src)) return(list(kind = "bad", value = src))
  # a template figure (any `template: {name: }`, as tflplanner reads it, or
  # a template SPEC), or one with the content key `figure:`, with analyses
  # of its own (forest_hr): it reads its own ARD, though no source is said
  tpl <- (is.list(o$template) && !is.null(o$template$name)) || !is.null(.tpl_spec_of(o))
  if ((tpl || !is.null(o$figure)) && has_own) {
    return(list(kind = "own", id = id))
  }
  list(kind = "none")
}
