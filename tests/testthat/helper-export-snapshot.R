# The package's interface as three tables, written by
# tools/export-snapshot.R into tests/testthat/fixtures/export-snapshot/ and
# compared there by test-export-snapshot.R:
# - user: the exports a user calls (no leading dot), each with its formals;
# - dot: the dot exports another package calls, each with its formals;
# - schema: tfl_schema()'s shape, per function its package, stage, fields
#   and arguments (names and types; no text, which changes on its own).
# One cell per list, its items joined by "; ".

es_formals <- function(f) {
  fm <- formals(f)
  if (!length(fm)) return("")
  out <- character(length(fm))
  for (i in seq_along(fm)) {
    # (no default: the empty symbol, read in place, never passed on)
    out[i] <- if (identical(fm[[i]], quote(expr = ))) names(fm)[i] else {
      paste0(names(fm)[i], " = ", paste(deparse(fm[[i]]), collapse = " "))
    }
  }
  paste(out, collapse = "; ")
}

es_exports <- function(dot = FALSE, pkg = "tflspec") {
  ns <- asNamespace(pkg)
  nm <- sort(getNamespaceExports(pkg))
  nm <- nm[startsWith(nm, ".") == dot]
  data.frame(name = nm,
             kind = vapply(nm, function(n) if (is.function(get(n, ns))) "function" else "object", "",
                           USE.NAMES = FALSE),
             formals = vapply(nm, function(n) {
               x <- get(n, ns)
               if (is.function(x)) es_formals(x) else ""
             }, "", USE.NAMES = FALSE),
             stringsAsFactors = FALSE)
}

es_schema <- function() {
  s <- tflspec::tfl_schema()
  fn <- sort(names(s))
  one <- function(x, k) {
    v <- x[[k]]
    if (is.null(v)) "" else paste(as.character(v), collapse = "; ")
  }
  data.frame(fn = fn,
             package = vapply(fn, function(n) one(s[[n]], "package"), "", USE.NAMES = FALSE),
             stage = vapply(fn, function(n) one(s[[n]], "stage"), "", USE.NAMES = FALSE),
             fields = vapply(fn, function(n) paste(sort(names(s[[n]])), collapse = "; "), "",
                             USE.NAMES = FALSE),
             args = vapply(fn, function(n) paste(names(s[[n]]$args), collapse = "; "), "",
                           USE.NAMES = FALSE),
             arg_types = vapply(fn, function(n) {
               a <- s[[n]]$args
               paste(vapply(a, function(x) if (is.list(x)) x$type %||% "" else "", ""), collapse = "; ")
             }, "", USE.NAMES = FALSE),
             stringsAsFactors = FALSE)
}

es_makers <- list(user = function() es_exports(dot = FALSE), dot = function() es_exports(dot = TRUE),
                  schema = function() es_schema())
es_tables <- function(which = names(es_makers)) lapply(es_makers[which], function(f) f())

es_dir <- function(root = ".") file.path(root, "tests", "testthat", "fixtures", "export-snapshot")

es_write <- function(root = ".") {
  d <- es_dir(root)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  tabs <- es_tables()
  for (k in names(tabs)) {
    utils::write.csv(tabs[[k]], file.path(d, paste0(k, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  }
  invisible(file.path(d, paste0(names(tabs), ".csv")))
}

es_read <- function(file) {
  utils::read.csv(file, colClasses = "character", na.strings = character(), fileEncoding = "UTF-8")
}

# The rows of `now` and `then` (by their first column) that differ, in words
es_diff <- function(now, then) {
  key <- names(now)[1L]
  added <- setdiff(now[[key]], then[[key]])
  removed <- setdiff(then[[key]], now[[key]])
  both <- intersect(now[[key]], then[[key]])
  changed <- both[vapply(both, function(k) {
    !identical(unlist(now[now[[key]] == k, ]), unlist(then[then[[key]] == k, ]))
  }, NA)]
  c(if (length(added)) paste("added:", paste(added, collapse = ", ")),
    if (length(removed)) paste("removed:", paste(removed, collapse = ", ")),
    if (length(changed)) paste("changed:", paste(changed, collapse = ", ")))
}
