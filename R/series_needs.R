# A series' `needs:` (spec 1-3-6, SR0300): the packages its templates need,
# each with the version, written as in a DESCRIPTION file:
#
#   needs: [tflspec (>= 0.1.0), cardx (>= 0.3.0), dplyr]
#
# Checked when a report is made (.tr_resolve(), .series_style_below()).  A
# written program runs without tflspec, so study_setup.R checks the others.

.series_needs_re <- "^([A-Za-z][A-Za-z0-9.]*)(?:\\s*\\(\\s*(>=|>|==|<=|<)\\s*([0-9][0-9.x-]*)\\s*\\))?$"

# `needs:` as written -> a data frame: package, op, version (NA: any)
.series_needs <- function(needs, series, file, fn) {
  none <- data.frame(package = character(), op = character(), version = character(), stringsAsFactors = FALSE)
  if (!length(needs)) return(none)
  x <- if (is.character(needs) || is.list(needs)) unlist(needs)
  x <- if (is.character(x)) trimws(unlist(strsplit(x, ",", fixed = TRUE)))
  # (a last `.x` is any: `0.x`, as the bundled series has it, is 0)
  v <- sub("[.]x$", "", sub(.series_needs_re, "\\3", x, perl = TRUE))
  bad <- !grepl(.series_needs_re, x, perl = TRUE) | grepl("x|[.-]$|[.-]{2}", v)
  if (!length(x) || any(bad)) {
    stop(fn, ": series \"", series, "\": needs: is a list of packages, as in a DESCRIPTION file ",
         "(`[tflspec (>= 0.1.0), cardx]`)", if (any(bad)) paste0("; got `", x[bad][1L], "`"), " (", file, ").",
         call. = FALSE)
  }
  na <- function(s) ifelse(nzchar(s), s, NA_character_)
  data.frame(package = sub(.series_needs_re, "\\1", x, perl = TRUE),
             op = na(sub(.series_needs_re, "\\2", x, perl = TRUE)),
             version = na(v), stringsAsFactors = FALSE)
}

# one need as text: cardx (>= 0.3.0)
.series_need_text <- function(package, op, version) {
  ifelse(is.na(version), package, sprintf("%s (%s %s)", package, op, version))
}

# the installed version of a package ("R": R's), NA for none
.series_need_have <- function(package) {
  if (identical(package, "R")) return(as.character(getRversion()))
  if (!nzchar(system.file(package = package))) return(NA_character_)
  as.character(utils::packageVersion(package))
}

# Stops when a package a series needs is not there, or is another version
# (numeric_version(): package_version() takes no version of one number, 0)
.series_needs_check <- function(s, who) {
  n <- s$needs
  for (i in seq_len(NROW(n))) {
    have <- .series_need_have(n$package[i])
    ok <- !is.na(have) &&
      (is.na(n$version[i]) || match.fun(n$op[i])(numeric_version(have), numeric_version(n$version[i])))
    if (!ok) {
      stop(who, ": series ", s$name, " needs ", .series_need_text(n$package[i], n$op[i], n$version[i]), "; ",
           if (is.na(have)) "it is not installed" else paste(have, "is installed"), ".", call. = FALSE)
    }
  }
  invisible()
}

# What study_setup.R checks: each package the series read need, tflspec and
# tflplanner left out (no program uses them); NULL for none
.setup_series_needs <- function(read) {
  do.call(rbind, lapply(read, function(s) {
    n <- s$needs[!s$needs$package %in% c("tflspec", "tflplanner"), , drop = FALSE]
    if (nrow(n)) cbind(series = s$name, n, stringsAsFactors = FALSE)
  }))
}
# ... its lines (names and versions are only what .series_needs() takes)
.setup_series_needs_lines <- function(needs) {
  if (!NROW(needs)) return(character())
  one <- lapply(seq_len(nrow(needs)), function(i) {
    p <- needs$package[i]
    v <- needs$version[i]
    r <- identical(p, "R")
    cond <- c(if (!r) sprintf("nzchar(system.file(package = %s))", q(p)),
              if (!is.na(v)) sprintf("%s %s %s", if (r) "getRversion()" else sprintf("packageVersion(%s)", q(p)),
                                     needs$op[i], q(v)))
    if (!length(cond)) return(character())
    have <- if (r) "paste(getRversion(), \"is installed\")" else if (is.na(v)) q("it is not installed") else
      sprintf("if (nzchar(system.file(package = %s))) paste(packageVersion(%s), \"is installed\") else %s",
              q(p), q(p), q("it is not installed"))
    c(sprintf("if (!(%s)) {", paste(cond, collapse = " && ")),
      sprintf("  stop(%s,", q(sprintf("Series %s needs %s; ", needs$series[i],
                                      .series_need_text(p, needs$op[i], v)))),
      sprintf("       %s, \".\", call. = FALSE)", have),
      "}")
  })
  one <- unlist(one)
  if (!length(one)) return(character())
  c("# ---- the packages the study's series need (needs: of their series.yml)", one, "")
}
