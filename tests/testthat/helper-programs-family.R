# The programs-family fixtures' inputs (fixtures/programs-family/in/*.rds) were
# saved when a report still had `common:`.  Read now, a report's set is where
# its data says it (a report's `common:` is an old form, spec 9-3): the
# migration tfl_set_report_set() makes; and a listing's records are its data
# row (a listing's `data:` map is an old form, spec 9-3).  The fixtures stay
# as they were saved.
fx_inputs <- function(path) {
  x <- readRDS(path)
  rows <- function(o) {
    m <- o[["data"]]
    if (!identical(o[["kind"]], "listing") || !.listing_map_old(m)) return(o)
    id <- paste0(tolower(m$dataset), "_sub")
    row <- list(id = id, from = m$dataset)
    row$population <- m$population
    row$where <- m$where
    row$arrange <- m$sort
    row$then <- m$steps
    o$data <- list(source = "dataset", data = id)
    o$ard <- list(analysis_data = list(row))
    o
  }
  move <- function(o) {
    if (!is.list(o)) return(o)
    o <- rows(o)
    if (is.null(o[["common"]])) return(o)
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
