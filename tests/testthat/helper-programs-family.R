# The programs-family fixtures' inputs (fixtures/programs-family/in/*.rds) were
# saved when a report still had `common:`.  Read now, a report's set is where
# its data says it (a report's `common:` is an old form, spec 9-3): the
# migration tfl_set_report_set() makes.  The fixtures stay as they were saved.
fx_inputs <- function(path) {
  x <- readRDS(path)
  move <- function(o) {
    if (!is.list(o) || is.null(o[["common"]])) return(o)
    pop <- o$common[["population"]]
    o$common <- NULL
    if (is.null(pop)) o else tfl_set_report_set(o, pop, x$study)
  }
  x$reports <- lapply(x$reports, function(r) {
    r$output <- move(r$output)
    r$spec_output <- move(r$spec_output)
    r
  })
  x
}
