# The generic `call` piece: `p <- p + fn(data = ..., aes(...), pos..., args...)`
# for any ggplot2 (or extension package) function -- the escape hatch for
# what the curated geom catalog (fig_geoms.R) does not cover, without going
# all the way to free-form R code (layer_code / a data step's code).
#
# Used in two places, both written the same way:
#   layers:  {layer: call, fn, package, data, aes, pos, args, base}
#   plot.add: the same, minus `layer` and `base`
#
# .fig_build_call() writes one call's R code (recursively, for nested calls
# such as element_text(), unit(), arrow() ...); .fig_arg_code() writes one
# argument's value per the YAML -> R table in the design doc.  Every call
# this writes is checked with parse() before being handed back.

.is_r <- function(x) inherits(x, "tfl_r")

# packages a generated call is always free to call bare (already library()'d
# by every generated script, or by the ones the call mechanism itself adds).
.fig_bare_pkgs <- c("ggplot2", "ggsurvfit", "patchwork", "dplyr")

# `fn` split on "::", else (fn, package) as given.
.fig_resolve_fn <- function(fn, package = NULL) {
  if (grepl("::", fn, fixed = TRUE)) {
    parts <- strsplit(fn, "::", fixed = TRUE)[[1L]]
    return(list(pkg = parts[1L], fn = parts[2L]))
  }
  list(pkg = package, fn = fn)
}

# ggplot2 -> ggsurvfit -> patchwork, the first that exports `fn`; else the
# call catalog's package (installed or not).
.fig_find_pkg <- function(fn) {
  for (pkg in c("ggplot2", "ggsurvfit", "patchwork")) {
    if (requireNamespace(pkg, quietly = TRUE) && fn %in% getNamespaceExports(pkg)) return(pkg)
  }
  cc <- .fig_calls()
  if (fn %in% cc$fn) return(cc$package[match(fn, cc$fn)])
  NULL
}

.fig_calls <- function() {
  if (is.null(.fig_registry$calls)) {
    .fig_registry$calls <- .csv_read(
      system.file("fig", "calls.csv", package = "tflspec", mustWork = TRUE),
      stringsAsFactors = FALSE, na.strings = "")
  }
  .fig_registry$calls
}

# `fn` or `pkg::fn`, recording what a bare call needs added to `library()`
# lines (ggsurvfit/patchwork) or to the "# also needs" line (other packages).
.fig_call_text <- function(fn, pkg, needs_env) {
  pkg <- pkg %||% "ggplot2"
  if (pkg %in% .fig_bare_pkgs) {
    if (pkg %in% c("ggsurvfit", "patchwork") && !is.null(needs_env)) {
      needs_env$libs <- union(needs_env$libs, pkg)
    }
    return(fn)
  }
  if (!is.null(needs_env)) needs_env$pkgs <- union(needs_env$pkgs, pkg)
  paste0(pkg, "::", fn)
}

.fig_num_code <- function(x) {
  if (is.na(x)) return("NA")
  if (is.infinite(x)) return(if (x > 0) "Inf" else "-Inf")
  format(x, trim = TRUE, scientific = FALSE)
}

# A name as a function argument (backtick if not syntactic) or as a c()/
# list() name (quoted if not syntactic).
.fig_arg_name <- function(nm, vector = FALSE) {
  if (nzchar(nm) && make.names(nm) == nm) return(nm)
  if (vector) q(nm) else paste0("`", nm, "`")
}

# One design value's R code (recursive): x is a YAML-parsed scalar, sequence
# (list) or map; expr = TRUE inside aes()/vars() writes a plain string as an
# expression (unquoted) instead of a quoted string.
.fig_arg_code <- function(x, expr = FALSE, needs_env = NULL) {
  if (is.null(x)) return("NULL")
  if (inherits(x, "tfl_unset")) return("tflspec::tfl_unset()")
  if (.is_r(x)) return(as.character(x)[1L])
  if (is.list(x)) {
    nms <- names(x)
    if (!is.null(nms) && "fn" %in% nms) return(.fig_build_call(x, needs_env))
    if (!is.null(nms) && any(nzchar(nms))) {
      items <- vapply(seq_along(x), function(i) {
        nm <- nms[i]
        code <- .fig_arg_code(x[[i]], expr = FALSE, needs_env = needs_env)
        if (nzchar(nm)) paste0(.fig_arg_name(nm, vector = TRUE), " = ", code) else code
      }, character(1))
      return(paste0("c(", paste(items, collapse = ", "), ")"))
    }
    items <- vapply(x, .fig_arg_code, character(1), expr = expr, needs_env = needs_env)
    if (!length(items)) return("c()")
    return(paste0("c(", paste(items, collapse = ", "), ")"))
  }
  if (length(x) > 1L) {
    items <- vapply(x, function(v) .fig_arg_code(v, expr = expr, needs_env = needs_env), character(1))
    return(paste0("c(", paste(items, collapse = ", "), ")"))
  }
  if (is.logical(x)) return(if (is.na(x)) "NA" else if (isTRUE(x)) "TRUE" else "FALSE")
  if (is.numeric(x)) return(.fig_num_code(x))
  if (expr) return(as.character(x))
  q(as.character(x))
}

# One call's code: fn(data = ..., aes(...), pos..., args...). `spec` is a
# list with fn (required), package, data, aes, pos, args -- from a `call`
# layer, a `plot.add` element, or a nested {fn: ..., args: ...} value.
.fig_build_call <- function(spec, needs_env = NULL) {
  fn <- spec$fn
  if (is.null(fn) || !nzchar(fn)) stop("call: `fn` is required", call. = FALSE)
  rf <- .fig_resolve_fn(fn, spec$package)
  fn_name <- rf$fn
  pkg <- rf$pkg %||% .fig_find_pkg(fn_name) %||% "ggplot2"
  call_text <- .fig_call_text(fn_name, pkg, needs_env)
  is_expr_fn <- fn_name %in% c("aes", "vars")
  parts <- character()
  if (!is.null(spec$data)) parts <- c(parts, paste0("data = ", spec$data))
  if (!is.null(spec$aes) && length(spec$aes)) {
    a_items <- vapply(seq_along(spec$aes), function(i) {
      paste0(names(spec$aes)[i], " = ", .fig_arg_code(spec$aes[[i]], expr = TRUE, needs_env = needs_env))
    }, character(1))
    parts <- c(parts, paste0("aes(", paste(a_items, collapse = ", "), ")"))
  }
  if (!is.null(spec$pos) && length(spec$pos)) {
    parts <- c(parts, vapply(spec$pos, .fig_arg_code, character(1), expr = is_expr_fn, needs_env = needs_env))
  }
  if (!is.null(spec$args) && length(spec$args)) {
    nms <- names(spec$args)
    a_items <- vapply(seq_along(spec$args), function(i) {
      paste0(.fig_arg_name(nms[i]), " = ", .fig_arg_code(spec$args[[i]], expr = is_expr_fn, needs_env = needs_env))
    }, character(1))
    parts <- c(parts, a_items)
  }
  paste0(call_text, "(", paste(parts, collapse = ", "), ")")
}

# A `call` layer or `plot.add` element's code: the assignment line(s), plus
# what it needs (libs to add to library(), packages to note as "# also
# needs"). Errors (not just warns) when the generated call does not parse.
.fig_call_code <- function(spec, target = "p", plus = TRUE) {
  needs_env <- new.env(parent = emptyenv())
  needs_env$libs <- character()
  needs_env$pkgs <- character()
  call_text <- .fig_build_call(spec, needs_env)
  line <- if (plus) sprintf("%s <- %s + %s", target, target, call_text) else sprintf("%s <- %s", target, call_text)
  parsed <- tryCatch(parse(text = line), error = function(e) e)
  if (inherits(parsed, "error")) {
    stop("Could not generate valid R code for `", spec$fn %||% "?", "`: ", conditionMessage(parsed), call. = FALSE)
  }
  list(line = line, call = call_text, libs = needs_env$libs, pkgs = needs_env$pkgs)
}

