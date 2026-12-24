# A study's define levels for a test: `adam_meta:` rows in spec/defaults.yml
# and `adam_levels: define_spec` in study.yml, so the study's data carry the
# code lists' order.  `lists`: list(list(dataset, variable, values), ...).
define_levels_set <- function(d, lists) {
  oid <- function(x) paste0("CL.", x$dataset, ".", x$variable)
  vars <- vapply(lists, function(x) sprintf("    - {dataset: %s, variable: %s, codelist: %s}", x$dataset, x$variable, oid(x)), "")
  cls <- unlist(lapply(lists, function(x) sprintf("    - {codelist: %s, value: %s, order: %d}", oid(x), x$values, seq_along(x$values))))
  f <- file.path(d, "spec", "defaults.yml")
  writeLines(c(if (file.exists(f)) readLines(f), "adam_meta:", "  variables:", vars, "  codelists:", cls), f)
  s <- file.path(d, "study.yml")
  y <- readLines(s)
  at <- grep("^settings:", y)
  y <- if (length(at)) append(y, "  adam_levels: define_spec", at[1L]) else c(y, "settings:", "  adam_levels: define_spec")
  writeLines(y, s)
  invisible(d)
}
