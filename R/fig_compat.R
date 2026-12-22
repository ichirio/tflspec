# ggplot2 3.5 / 4.0: which version a figure design's script is written for,
# and what differs between the two for the `call` pieces (fig_call.R).
#
# inst/fig/ggplot2_compat.csv lists the differences, one row each:
#   package, fn, arg   the function (and argument); `*` globs (theme_*, scale_*)
#   change             fn_added | fn_renamed | fn_deprecated | arg_added |
#                      arg_renamed | arg_removed | arg_deprecated |
#                      value_deprecated | behaviour
#   from               the ggplot2 version it happened in
#   replacement        the new name (or call) for renamed / deprecated ones
#   level              error (does not work in the target) | warning | info
#
# What each change means for a target (ge = target >= from):
#   *_added       !ge: error in the design check
#                  ge and from > .fig_gg_floor: the script gets a version guard
#   *_renamed     written as the target's name (either way), with a comment
#   arg_removed    ge: error (the argument is dropped, not translated)
#   *_deprecated,  ge: written as it is
#   value_deprecated,
#   behaviour

.fig_gg_targets <- c("3.5", "4.0")

# the lowest ggplot2 the package allows: what needs no guard.  DESCRIPTION's
# `ggplot2 (>= ...)`; test-fig-compat.R keeps the two equal
.fig_gg_floor <- "3.5.2"

.fig_compat <- function() {
  if (is.null(.fig_registry$compat)) {
    .fig_registry$compat <- .csv_read(
      system.file("fig", "ggplot2_compat.csv", package = "tflspec", mustWork = TRUE),
      stringsAsFactors = FALSE, na.strings = "", colClasses = "character")
  }
  .fig_registry$compat
}

# "4.0", 4, "4.0.3" -> "4.0"; an error for other than 3.5 / 4.0
.fig_norm_version <- function(x, what = "ggplot2_version") {
  s <- if (is.numeric(x)) formatC(x, format = "f", digits = 1) else trimws(as.character(x)[1L])
  mm <- sub("^(\\d+)\\.(\\d+).*$", "\\1.\\2", s)
  if (grepl("^\\d+$", s)) mm <- paste0(s, ".0")
  if (!mm %in% .fig_gg_targets) {
    stop(sprintf("%s must be one of %s, not '%s'", what,
                 paste(q(.fig_gg_targets), collapse = ", "), s), call. = FALSE)
  }
  mm
}

# target (major.minor) >= a version such as "3.4.0"
.fig_ver_ge <- function(target, from) {
  if (is.na(from) || !nzchar(from)) return(TRUE)
  numeric_version(paste0(target, ".9999")) >= numeric_version(from)
}

.gg_memo <- new.env(parent = emptyenv())
.gg_memo$glob <- list()
.fig_installed_gg <- function() {
  # (packageVersion() reads the DESCRIPTION file each time)
  v <- .gg_memo$v %||% (.gg_memo$v <- utils::packageVersion("ggplot2"))
  mm <- paste(v$major, v$minor, sep = ".")
  if (mm %in% .fig_gg_targets) mm else if (v >= "4.0.0") "4.0" else "3.5"
}

# the target: list(version, explicit, source)
.fig_target_version <- function(ggplot2_version = NULL, design = NULL) {
  from <- list(argument = ggplot2_version,
               design = if (!is.null(design)) design$ggplot2_version,
               option = .ctx("ggplot2_version"))
  for (src in names(from)) {
    x <- from[[src]]
    if (!is.null(x) && length(x) && !is.na(x[1L]) && nzchar(as.character(x[1L]))) {
      return(list(version = .fig_norm_version(x, if (src == "argument") "ggplot2_version"
                                                  else if (src == "design") "the design's ggplot2_version"
                                                  else "option tflspec.ggplot2_version"),
                  explicit = TRUE, source = src))
    }
  }
  list(version = .fig_installed_gg(), explicit = FALSE, source = "installed")
}

# glob match: one pattern against many names, or many patterns against one
.fig_glob <- function(pattern, x) {
  if (length(pattern) != 1L) {
    return(vapply(pattern, function(p) any(.fig_glob(p, x)), logical(1), USE.NAMES = FALSE))
  }
  if (is.na(pattern) || !nzchar(pattern)) return(rep(FALSE, length(x)))
  rx <- .gg_memo$glob[[pattern]]
  if (is.null(rx)) {
    rx <- utils::glob2rx(pattern)
    .gg_memo$glob[[pattern]] <- rx
  }
  grepl(rx, x)
}

# One call spec (and its nested {fn:} calls) against the table for
# `target`: renames only (what the script is written with). Returns the
# spec rewritten, the renames (for the line's comment), the versions the
# written code needs (guard) and errors (part, field, problem).
.fig_compat_walk <- function(spec, target, part) {
  res <- list(spec = spec, renames = character(), guard = character(),
              features = character(),
              errors = data.frame(part = character(), field = character(),
                                  problem = character(), stringsAsFactors = FALSE))
  err <- function(f, x) res$errors[nrow(res$errors) + 1L, ] <<- list(part, f, x)
  need <- function(from, what) if (numeric_version(from) > .fig_gg_floor) {
    res$guard <<- c(res$guard, from); res$features <<- c(res$features, what)
  }
  tv <- paste("ggplot2", target)
  rf <- .fig_resolve_fn(spec$fn %||% "", spec$package)
  fn <- rf$fn
  if (!is.null(rf$pkg) && !identical(rf$pkg, "ggplot2")) fn <- ""
  pkg_prefix <- if (grepl("::", spec$fn %||% "", fixed = TRUE)) "ggplot2::" else ""
  cp <- .fig_compat()
  # (the same for every piece of a target: worked out once)
  key <- paste0("ge:", target, ":", paste(cp$from, collapse = "|"))
  ge <- .gg_memo[[key]]
  if (is.null(ge)) {
    ge <- vapply(cp$from, function(f) .fig_ver_ge(target, f), logical(1))
    .gg_memo[[key]] <- ge
  }
  if (nzchar(fn)) {
    # the function
    fr <- which(is.na(cp$arg) & cp$package == "ggplot2")
    for (r in fr) {
      old <- cp$fn[r]; new <- cp$replacement[r]; from <- cp$from[r]
      switch(cp$change[r],
        fn_added = if (.fig_glob(old, fn)) {
          if (!ge[r]) err("fn", sprintf("%s: %s() is not available (added in ggplot2 %s)", tv, fn, from))
          else need(from, paste0(fn, "()"))
        },
        fn_renamed = {
          if (ge[r] && identical(fn, old)) {
            res$renames <- c(res$renames, paste(old, "->", new))
            fn <- new
            need(from, paste0(new, "()"))
          } else if (!ge[r] && identical(fn, new)) {
            res$renames <- c(res$renames, paste(new, "->", old))
            fn <- old
          }
        })
    }
    res$spec$fn <- paste0(pkg_prefix, fn)
    # its arguments
    ar <- which(!is.na(cp$arg) & !is.na(cp$fn) & .fig_glob(cp$fn, fn))
    for (r in ar[cp$change[ar] == "arg_removed"]) {
      a <- cp$arg[r]
      if (ge[r] && a %in% names(res$spec$args)) {
        err(paste0("args$", a), sprintf("%s: %s() drops %s (not translated); use %s",
                                        tv, fn, a, cp$replacement[r]))
      }
    }
    for (r in ar[cp$change[ar] != "arg_removed"]) {
      a <- cp$arg[r]; new <- cp$replacement[r]; from <- cp$from[r]
      nms <- names(res$spec$args) %||% character()
      hit <- nms[.fig_glob(a, nms)]
      switch(cp$change[r],
        arg_added = for (h in hit) {
          if (!ge[r]) err(paste0("args$", h), sprintf("%s: %s(%s =) is not available (added in ggplot2 %s)", tv, fn, h, from))
          else need(from, sprintf("%s(%s =)", fn, h))
        },
        arg_renamed = {
          if (ge[r] && a %in% nms) {
            names(res$spec$args)[nms == a] <- new
            res$renames <- c(res$renames, paste(a, "->", new))
            need(from, sprintf("%s(%s =)", fn, new))
          } else if (!ge[r] && new %in% nms) {
            names(res$spec$args)[nms == new] <- a
            res$renames <- c(res$renames, paste(new, "->", a))
          }
        })
    }
  }
  # nested calls
  sub_walk <- function(x, where) {
    if (is.null(x) || .is_r(x) || !is.list(x)) return(x)
    nms <- names(x)
    if (!is.null(nms) && "fn" %in% nms) {
      s <- .fig_compat_walk(x, target, paste0(part, " > ", x$fn %||% "?"))
      res$renames <<- c(res$renames, s$renames)
      res$guard <<- c(res$guard, s$guard)
      res$features <<- c(res$features, s$features)
      res$errors <<- rbind(res$errors, s$errors)
      return(s$spec)
    }
    for (i in seq_along(x)) {
      xi <- sub_walk(x[[i]], where)
      if (!is.null(xi)) x[[i]] <- xi
    }
    x
  }
  for (f in c("aes", "pos", "args")) {
    if (!is.null(res$spec[[f]])) res$spec[[f]] <- sub_walk(res$spec[[f]], f)
  }
  res
}

# names the table knows for a function (its args and their replacements,
# and whether the function itself is in it): the installed-version checks
# of fig_call.R leave these to the table, so a name of the other version is
# not reported as unknown.
.fig_compat_names <- function(fn) {
  cp <- .fig_compat()
  cp <- cp[cp$package == "ggplot2", , drop = FALSE]
  a <- cp[!is.na(cp$arg) & .fig_glob(cp$fn, fn), , drop = FALSE]
  f <- cp[is.na(cp$arg) & (.fig_glob(cp$fn, fn) | (!is.na(cp$replacement) & cp$replacement == fn)), , drop = FALSE]
  list(args = unique(c(a$arg, a$replacement[!is.na(a$replacement)])),
       arg_globs = a$arg[grepl("*", a$arg, fixed = TRUE)],
       fn = nrow(f) > 0L)
}

# the guard line(s) for the script: only when a feature above the floor is written
.fig_guard_code <- function(guard, features) {
  if (!length(guard)) return(character())
  v <- as.character(max(numeric_version(guard)))
  c(sprintf("# needs ggplot2 >= %s: %s", v, paste(unique(features), collapse = ", ")),
    sprintf("stopifnot(utils::packageVersion(\"ggplot2\") >= \"%s\")", v))
}
