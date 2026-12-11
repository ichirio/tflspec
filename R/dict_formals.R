# ============================================================================
#  The function dictionary's functions, as their packages define them
# ----------------------------------------------------------------------------
#  The dictionary (inst/spec/schema.yml, inst/ard/*.csv) writes only what a
#  function's formals do not say (types, choices, words for a person); the
#  argument names and defaults are the installed package's (1-20-4).  When
#  the code runs, the installed formals are the last word.
#
#  What a maintainer keeps is the difference between the oldest version
#  tflspec supports (DESCRIPTION's minimum) and the latest: an argument one
#  of them has and the other does not.  inst/dict/arg_changes.csv holds
#  those rows only -- a function that did not change has none -- and it is
#  written by data-raw/dict/ (each environment's formals, then their
#  difference), never by hand.  The drift test (test-dict-drift.R) fails
#  only on a difference that has no row there, or a row whose difference
#  is gone, so a package that did not change needs nothing (tflspec#1075).
# ============================================================================

# The dictionary's functions of other packages: package, fn and where the
# dictionary names it (schema, ard, model, passed).  tflspec's own
# functions are not here (they change with tflspec).
.dict_scope <- function() {
  sch <- .schema_all(figure = FALSE)
  pk <- vapply(sch, function(e) e$package %||% "rtfreporter", "")
  sch_rows <- data.frame(package = pk, fn = names(sch), from = "schema", stringsAsFactors = FALSE)
  sch_rows <- sch_rows[sch_rows$package != "tflspec" & !startsWith(sch_rows$fn, "."), , drop = FALSE]
  split_call <- function(calls, from) {
    calls <- unique(calls[grepl("::", calls, fixed = TRUE)])
    data.frame(package = sub("::.*$", "", calls), fn = sub("^.*::", "", calls), from = rep(from, length(calls)),
               stringsAsFactors = FALSE)
  }
  out <- rbind(sch_rows,
               split_call(.ard_catalog_csv("functions.csv")$call, "ard"),
               split_call(.ard_catalog_csv("model_args.csv")$fn, "model"),
               split_call(.ard_catalog_csv("passed_args.csv")$passed_to, "passed"))
  out <- out[!duplicated(out[c("package", "fn")]), , drop = FALSE]
  out <- out[order(out$package, out$fn), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# One function's formals as rows: its arguments in order, each default as
# R writes it ("" for none) and whether it is required.  An S3 generic's
# data.frame method (the one an analysis calls) is a function of its own,
# `<fn>.data.frame`.  No rows for a package or a function not installed.
.dict_fn_formals <- function(package, fn) {
  if (!requireNamespace(package, quietly = TRUE)) return(NULL)
  ns <- asNamespace(package)
  f <- tryCatch(getExportedValue(package, fn), error = function(e) NULL)
  if (!is.function(f)) return(NULL)
  one <- function(name, fm) {
    # (a function of no arguments, element_blank(): one row, `arg` empty,
    # so that it is seen to exist)
    if (!length(fm)) {
      return(data.frame(package = package, version = format(utils::packageVersion(package)), fn = name,
                        arg = "", pos = 0L, default = "", required = FALSE, has_dots = FALSE,
                        stringsAsFactors = FALSE))
    }
    nms <- names(fm)
    dflt <- vapply(fm, function(v) {
      if (is.symbol(v) && !nzchar(as.character(v))) "" else paste(deparse(v, width.cutoff = 500L), collapse = " ")
    }, "", USE.NAMES = FALSE)
    req <- vapply(fm, function(v) is.symbol(v) && !nzchar(as.character(v)), NA, USE.NAMES = FALSE) &
      nms != "..."
    data.frame(package = rep(package, length(nms)),
               version = rep(format(utils::packageVersion(package)), length(nms)),
               fn = rep(name, length(nms)), arg = nms, pos = seq_along(nms),
               default = dflt, required = req, has_dots = rep("..." %in% nms, length(nms)),
               stringsAsFactors = FALSE)
  }
  rows <- list(one(fn, formals(f)))
  m <- tryCatch(utils::getS3method(fn, "data.frame", envir = ns), error = function(e) NULL)
  if (is.function(m)) rows[[2L]] <- one(paste0(fn, ".data.frame"), formals(m))
  do.call(rbind, rows)
}

# Every function of the scope, its formals (what data-raw/dict/build.R
# writes for one environment)
.dict_formals <- function(scope = .dict_scope()) {
  rows <- Map(.dict_fn_formals, scope$package, scope$fn)
  out <- do.call(rbind, c(list(.dict_formals_empty()), unname(rows)))
  rownames(out) <- NULL
  out
}

.dict_formals_empty <- function() {
  data.frame(package = character(), version = character(), fn = character(), arg = character(),
             pos = integer(), default = character(), required = logical(), has_dots = logical(),
             stringsAsFactors = FALSE)
}

# The oldest environment from several (data-raw/dict/diff.R): each
# package's rows from the environment that has its lowest version.  The
# oldest versions cannot always be installed together (ggsurvfit 1.1.0
# needs a cards newer than 0.8.0 through gtsummary), so CI writes them in
# more than one environment.
.dict_oldest <- function(snaps) {
  all <- do.call(rbind, Map(function(d, i) cbind(d, .env = i), snaps, seq_along(snaps)))
  pick <- vapply(split(all, all$package), function(d) {
    v <- tapply(d$version, d$.env, `[`, 1L)
    as.integer(names(v)[order(numeric_version(v))[1L]])
  }, 0L)
  out <- all[all$.env == pick[all$package], setdiff(names(all), ".env"), drop = FALSE]
  rownames(out) <- NULL
  out
}

# The difference of two environments' formals (`old`, the oldest supported
# versions; `new`, the latest): one row an argument one has and the other
# does not (`change`: added or removed), or a function one has and the
# other does not (`arg` empty).  A function both have alike: no row.
# `min_version` is the oldest version's; the latest's is not written, so a
# new release that changes nothing changes nothing here.
.dict_arg_changes <- function(old, new) {
  key <- function(d) paste(d$package, d$fn, d$arg, sep = "\r")
  fkey <- function(d) paste(d$package, d$fn, sep = "\r")
  ver <- function(d) tapply(d$version, d$package, `[`, 1L)
  vo <- ver(old)
  vn <- ver(new)
  # only the packages both environments have: one missing is not a change
  both <- intersect(names(vo), names(vn))
  old <- old[old$package %in% both, , drop = FALSE]
  new <- new[new$package %in% both, , drop = FALSE]
  fn_add <- unique(new[!fkey(new) %in% fkey(old), c("package", "fn")])
  fn_del <- unique(old[!fkey(old) %in% fkey(new), c("package", "fn")])
  both_fn <- function(d) d[fkey(d) %in% intersect(fkey(old), fkey(new)), , drop = FALSE]
  a_add <- both_fn(new)[!key(both_fn(new)) %in% key(old) & nzchar(both_fn(new)$arg), c("package", "fn", "arg")]
  a_del <- both_fn(old)[!key(both_fn(old)) %in% key(new) & nzchar(both_fn(old)$arg), c("package", "fn", "arg")]
  mk <- function(d, change) {
    if (!nrow(d)) return(NULL)
    if (is.null(d$arg)) d$arg <- ""
    data.frame(package = d$package, fn = d$fn, arg = d$arg, change = change,
               min_version = unname(vo[d$package]), stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, c(list(data.frame(package = character(), fn = character(), arg = character(),
                                          change = character(), min_version = character(),
                                          stringsAsFactors = FALSE)),
                          list(mk(fn_add, "added"), mk(fn_del, "removed"),
                               mk(a_add, "added"), mk(a_del, "removed"))))
  out <- out[order(out$package, out$fn, out$arg), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The committed differences (inst/dict/arg_changes.csv)
.dict_arg_changes_file <- function() {
  f <- system.file("dict", "arg_changes.csv", package = "tflspec")
  if (!nzchar(f)) return(.dict_arg_changes(.dict_formals_empty(), .dict_formals_empty()))
  d <- .csv_read(f, colClasses = "character", na.strings = "")
  d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
  d
}

# The arguments the dictionary itself names, by function: package, fn,
# arg and where (schema, ard, model, passed).  An ARD function's are its
# data.frame method's when it has one (what an analysis calls).
.dict_curated_args <- function() {
  sch <- .schema_all(figure = FALSE)
  rows <- lapply(names(sch), function(nm) {
    e <- sch[[nm]]
    pkg <- e$package %||% "rtfreporter"
    a <- names(e$args)
    if (identical(pkg, "tflspec") || startsWith(nm, ".") || !length(a)) return(NULL)
    data.frame(package = pkg, fn = nm, arg = a, from = "schema", stringsAsFactors = FALSE)
  })
  csv <- function(d, call, from) {
    d <- d[grepl("::", d[[call]], fixed = TRUE), , drop = FALSE]
    data.frame(package = sub("::.*$", "", d[[call]]), fn = sub("^.*::", "", d[[call]]), arg = d$arg,
               from = rep(from, nrow(d)), stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, c(rows, list(csv(.ard_catalog_csv("args.csv"), "call", "ard"),
                                     csv(.ard_catalog_csv("model_args.csv"), "fn", "model"),
                                     csv(.ard_catalog_csv("passed_args.csv"), "passed_to", "passed"))))
  out <- out[!duplicated(out[c("package", "fn", "arg")]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# What a maintainer reads after the differences change (data-raw/dict/
# report.R): `curated`, the recorded differences of an argument the
# dictionary itself describes (gone in one of the versions: its row may
# need `since:` or a note); `uncurated`, the arguments a newer version
# adds to a function the dictionary describes, with no row of their own
# (typed from the formals until someone describes them).  A report, not a
# check: neither stops anything.
.dict_drift_report <- function(changes = .dict_arg_changes_file(), curated = .dict_curated_args()) {
  key <- function(d) paste(d$package, d$fn, d$arg, sep = "\r")
  fkey <- function(d) paste(d$package, d$fn, sep = "\r")
  ch <- changes[nzchar(changes$arg), , drop = FALSE]
  list(curated = ch[key(ch) %in% key(curated), , drop = FALSE],
       uncurated = ch[ch$change == "added" & fkey(ch) %in% fkey(curated) & !key(ch) %in% key(curated), ,
                      drop = FALSE])
}
