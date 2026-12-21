# the study helpers a script's code carries, in the helper file's order: the
# ones it calls and the ones those call
.fig_helpers_carried <- function(code) {
  defs <- .study_helper_defs()
  fns <- names(defs)
  used <- .helpers_called(code, fns)
  repeat {
    more <- union(used, .helpers_called(unlist(defs[used]), fns))
    if (length(more) == length(used)) break
    used <- more
  }
  intersect(fns, used)
}

