# ============================================================================
#  What a function's `...` is (1-20-4-3..5, tflspec#1075)
# ----------------------------------------------------------------------------
#  inst/dict/dots.csv has one row per function of the dictionary (the
#  schema's functions, the ARD functions and the functions they pass
#  arguments to) whose formals have `...`; a function with no `...` has no
#  row ("absent" is not "ignored").  Its `kind`, several `|`-separated:
#
#    forwards  passes them on to another function (`receivers`, for a
#              person to read: which function takes a name is still
#              passed_args.csv's, keyed by the caller)
#    reads     reads the names itself (list(...), rlang::list2(...)): the
#              names are described like the formals
#    variadic  a list of values, which may carry names (c(label = 1)): not
#              an argument list
#    ignored   present but not used, or rejected (rlang::check_dots_empty())
#    unknown   not known
#
#  `status` is `auto` (proposed by data-raw/dict/dots.R from the body, the
#  check_dots_* calls and the help's \item{...}) or `confirmed` (a person
#  looked; the proposal never overwrites it).  Only a confirmed row changes
#  what a check does (.dots_kind()); a person confirms the rows that change
#  validation or the GUI.  An auto row leaves the check as it was.
# ============================================================================

.dots_kinds <- c("forwards", "reads", "variadic", "ignored", "unknown")

.dict_dots_empty <- function() {
  data.frame(package = character(), fn = character(), kind = character(), receivers = character(),
             status = character(), note = character(), stringsAsFactors = FALSE)
}

.dict_dots_store <- new.env(parent = emptyenv())

# The committed rows (inst/dict/dots.csv), read once
.dict_dots_file <- function() {
  hit <- .dict_dots_store$rows
  if (!is.null(hit)) return(hit)
  f <- system.file("dict", "dots.csv", package = "tflspec")
  d <- if (nzchar(f)) .csv_read(f, colClasses = "character", na.strings = "") else .dict_dots_empty()
  d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
  .dict_dots_store$rows <- d
  d
}

# The confirmed kinds of a function's `...` (`call`: "pkg::fn", or a plain
# name with `package`, rtfreporter's by default): character() when there is
# no confirmed row -- the check then does what it did before the kinds.
# `method`: an S3 generic is looked up by its data.frame method's row
# first, then its own (the ARD checks, which read the method's formals,
# .ard_formals()); else the function's own row only.
.dots_kind <- function(call, package = NULL, method = FALSE, rows = .dict_dots_file()) {
  if (!is.character(call) || length(call) != 1L || is.na(call)) return(character())
  pkg <- if (grepl("::", call, fixed = TRUE)) sub("::.*$", "", call) else package %||% "rtfreporter"
  fn <- sub("^.*::", "", call)
  names <- c(if (method) paste0(fn, ".data.frame"), fn)
  r <- rows[rows$status == "confirmed" & rows$package == pkg & rows$fn %in% names, , drop = FALSE]
  if (!nrow(r)) return(character())
  r <- r[order(match(r$fn, names)), , drop = FALSE]
  k <- trimws(strsplit(r$kind[1L], "|", fixed = TRUE)[[1L]])
  k[k %in% .dots_kinds]
}

# ---- the proposal (data-raw/dict/dots.R) -----------------------------------

# One function of the dictionary as its package defines it: the exported
# function, or an S3 generic's data.frame method (`<fn>.data.frame`, the
# rows .dict_fn_formals() writes).  NULL when it is not installed.
.dict_dots_fun <- function(package, fn) {
  if (!requireNamespace(package, quietly = TRUE)) return(NULL)
  f <- tryCatch(getExportedValue(package, fn), error = function(e) NULL)
  if (is.function(f)) return(f)
  if (endsWith(fn, ".data.frame")) {
    m <- tryCatch(utils::getS3method(sub("\\.data\\.frame$", "", fn), "data.frame",
                                     envir = asNamespace(package)), error = function(e) NULL)
    if (is.function(m)) return(m)
  }
  NULL
}

# What a function's body does with `...`: list(kinds, receivers).  A call
# that takes `...` as one of its arguments is `forwards` to that function,
# unless the function collects them (list(...): `reads`; c(...): `variadic`).
# A check decides over the calls: check_dots_empty() is `ignored`, and so
# is check_dots_used() when nothing uses them; check_dots_unnamed() is
# `variadic`.  ...length(), ..1 are `variadic`; UseMethod() `forwards` to
# the methods.  The formals' defaults are walked too (glm(control =
# list(...))).  A body that never names `...` is `ignored`; one that names
# it in no call of these (missing(...)) says nothing (kinds empty).
.dict_dots_body <- function(f) {
  kinds <- character()
  recv <- character()
  checked <- FALSE
  used_check <- FALSE
  collect <- c("list", "list2", "dots_list", "enquos", "quos", "exprs", "enexprs", "dots_values",
               "match.call", "substitute", "eval_tidy", "alist", "names")
  values <- c("c", "paste", "paste0", "sum", "max", "min", "cbind", "rbind", "...length", "...elt",
              "dots_n", "rlang::dots_n")
  head_name <- function(h) {
    if (is.name(h)) return(as.character(h))
    if (is.call(h) && as.character(h[[1L]]) %in% c("::", ":::")) return(as.character(h[[3L]]))
    ""
  }
  walk <- function(e) {
    if (is.name(e)) {
      s <- as.character(e)
      if (grepl("^\\.\\.[0-9]+$", s)) kinds <<- c(kinds, "variadic")
      return(invisible())
    }
    if (!is.call(e)) return(invisible())
    h <- head_name(e[[1L]])
    has_dots <- any(vapply(as.list(e)[-1L], function(x) identical(x, quote(...)), NA))
    if (h %in% c("check_dots_empty", "check_dots_empty0")) checked <<- TRUE
    if (h == "check_dots_used") used_check <<- TRUE
    if (h == "check_dots_unnamed") kinds <<- c(kinds, "variadic")
    if (h %in% c("...length", "...elt", "...names")) kinds <<- c(kinds, "variadic")
    if (h == "UseMethod") {
      kinds <<- c(kinds, "forwards")
      recv <<- c(recv, "(S3 methods)")
    }
    if (has_dots && nzchar(h) && !h %in% c("function", "check_dots_used", "missing")) {
      if (h %in% collect) {
        kinds <<- c(kinds, "reads")
      } else if (h %in% values) {
        kinds <<- c(kinds, "variadic")
      } else {
        kinds <<- c(kinds, "forwards")
        recv <<- c(recv, h)
      }
    }
    for (k in seq_along(e)[-1L]) walk(e[[k]])
    if (!is.name(e[[1L]])) walk(e[[1L]])
    invisible()
  }
  fo <- formals(f)
  for (i in seq_along(fo)) if (is.call(fo[[i]])) walk(fo[[i]])
  walk(body(f))
  used <- c(all.names(body(f)), unlist(lapply(fo[vapply(fo, is.call, NA)], all.names)))
  if (checked || (!length(kinds) && (used_check || !"..." %in% used))) {
    return(list(kinds = "ignored", receivers = character()))
  }
  list(kinds = unique(kinds), receivers = unique(recv))
}

# The help's words for `...` (\item{...}{...} of the Rd whose alias is
# `fn`, else the generic's): "" when there is none.  `rd` is the package's
# Rd database (tools::Rd_db()).
.dict_dots_rd_text <- function(rd, fn) {
  if (!length(rd)) return("")
  alias <- function(r) {
    a <- r[vapply(r, function(x) identical(attr(x, "Rd_tag"), "\\alias"), NA)]
    vapply(a, function(x) paste(unlist(x), collapse = ""), "")
  }
  aliases <- lapply(rd, alias)
  for (nm in unique(c(fn, sub("\\.data\\.frame$", "", fn)))) {
    hit <- which(vapply(aliases, function(a) nm %in% a, NA))
    if (!length(hit)) next
    r <- rd[[hit[1L]]]
    args <- r[vapply(r, function(x) identical(attr(x, "Rd_tag"), "\\arguments"), NA)]
    for (a in args) {
      for (it in a) {
        if (!identical(attr(it, "Rd_tag"), "\\item") || length(it) < 2L) next
        lab <- it[[1L]]
        key <- paste(vapply(lab, function(x) {
          if (identical(attr(x, "Rd_tag"), "\\dots")) "..." else paste(unlist(x), collapse = "")
        }, ""), collapse = "")
        if (!grepl("...", key, fixed = TRUE)) next
        return(trimws(gsub("\\s+", " ", paste(unlist(it[[2L]]), collapse = ""))))
      }
    }
  }
  ""
}

# The kinds the help's words say: "not used", "must be empty" (`ignored`),
# "passed to" (`forwards`)
.dict_dots_rd_kinds <- function(txt) {
  t <- tolower(txt)
  c(if (grepl("^(not used|unused|ignored|currently (not used|unused|ignored))|must be empty|future extension", t)) {
    "ignored"
  },
    if (grepl("passed (on |along )?to|passed through|forwarded|further arguments", t)) "forwards")
}

# The proposed rows of every function of the scope whose formals have
# `...` (status auto)
.dict_dots_propose <- function(scope = .dict_scope()) {
  fm <- .dict_formals(scope)
  fns <- unique(fm[fm$has_dots %in% c(TRUE, "TRUE"), c("package", "fn")])
  rds <- list()
  rows <- lapply(seq_len(nrow(fns)), function(i) {
    pkg <- fns$package[i]
    fn <- fns$fn[i]
    f <- .dict_dots_fun(pkg, fn)
    if (is.null(f)) return(NULL)
    if (is.null(rds[[pkg]])) rds[[pkg]] <<- tryCatch(tools::Rd_db(pkg), error = function(e) list())
    b <- .dict_dots_body(f)
    txt <- .dict_dots_rd_text(rds[[pkg]], fn)
    rk <- .dict_dots_rd_kinds(txt)
    # (the body decides; the help, when the body says nothing.  A help
    # that disagrees on whether they are used at all is noted, for a person
    # to look at)
    k <- intersect(.dots_kinds, b$kinds)
    if (!length(k)) k <- intersect(.dots_kinds, rk)
    if (!length(k)) k <- "unknown"
    odd <- !identical(k, "unknown") && (("ignored" %in% rk) != ("ignored" %in% k)) && length(rk)
    note <- if (odd) paste0("help: ", substr(txt, 1L, 60L)) else ""
    data.frame(package = pkg, fn = fn, kind = paste(k, collapse = "|"),
               receivers = if ("forwards" %in% k) paste(sort(b$receivers), collapse = "|") else "",
               status = "auto", note = note, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(list(.dict_dots_empty()), rows))
  rownames(out) <- NULL
  out
}

# The file to write: the confirmed rows as they are, the proposal for the
# others (a function no longer of the scope, or with no `...`, loses its
# auto row; a confirmed row stays until a person removes it)
.dict_dots_merge <- function(old, new) {
  key <- function(d) paste(d$package, d$fn, sep = "\r")
  keep <- old[old$status == "confirmed", , drop = FALSE]
  out <- rbind(keep, new[!key(new) %in% key(keep), , drop = FALSE])
  out <- out[order(out$package, out$fn), , drop = FALSE]
  rownames(out) <- NULL
  out
}
