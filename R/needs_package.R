# The packages a report's program needs beyond the ones it attaches, said before any
# data is read: a study helper that takes its statistic from a package of its own
# (ard_risk_diff(), ratesci) would otherwise stop in the middle of the ARD step.
#
# inst/ard/needs.csv has them, one row a function (`call`, `package`, `what`: the
# number the package gives).  A new helper of that kind adds its row there, nothing
# here.  Three places read it: the written programs (.needs_lines()), an ARD made in
# the session (.needs_stop()) and tfl_check_spec() (.needs_check_rows()).

# Whether a package is installed (one place, so that a test can say one is not)
.needs_installed <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# The rows of needs.csv whose function `code` (a program's lines) calls
.needs_of <- function(code) {
  d <- .ard_catalog_csv("needs.csv")
  # (the programs without such a call, nearly all: not parsed)
  hit <- vapply(d$call, function(f) any(grepl(paste0(f, "("), code, fixed = TRUE)), NA)
  if (!any(hit)) return(d[0L, , drop = FALSE])
  called <- character()
  walk <- function(e) {
    if (is.call(e) && is.name(e[[1L]])) called <<- c(called, as.character(e[[1L]]))
    if (is.recursive(e)) for (x in as.list(e)) if (!missing(x) && !is.null(x)) walk(x)
  }
  p <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  # (not inside a helper the program carries: its definition is no call of it)
  is_fun <- function(e) is.call(e) && identical(e[[1L]], as.name("<-")) && is.call(e[[3L]]) &&
    identical(e[[3L]][[1L]], as.name("function"))
  for (e in as.list(p)) if (!is_fun(e)) walk(e)
  d <- d[d$call %in% called, , drop = FALSE]
  d[!duplicated(d$package), , drop = FALSE]
}

.needs_text <- function(d) {
  sprintf("%s needs the package %s: install.packages(\"%s\")",
          paste0(toupper(substr(d$what, 1L, 1L)), substring(d$what, 2L)), d$package, d$package)
}

# A program's lines that stop when a package is not there; none for most programs
.needs_lines <- function(code) {
  d <- .needs_of(code)
  if (!nrow(d)) return(NULL)
  sprintf("stopifnot(%s = requireNamespace(%s, quietly = TRUE))",
          encodeString(.needs_text(d), quote = "\""), encodeString(d$package, quote = "\""))
}

# The same in the session, before the code runs
.needs_stop <- function(code) {
  d <- .needs_of(code)
  d <- d[!vapply(d$package, .needs_installed, NA), , drop = FALSE]
  if (nrow(d)) .ard_stop(paste(.needs_text(d), collapse = "\n"))
  invisible(TRUE)
}

# tfl_check_spec()'s rows for `output`, a report with its template resolved: an error (the
# program stops), settled by the user (.check_user_rules): the report is right as it is.
# Its R is looked at text by text (an analysis's `post:`, `code:` ...): no program is made.
.needs_check_rows <- function(output, output_id) {
  txt <- unlist(rapply(list(output$ard$analyses, output$ard$analysis_data, output$content),
                       function(v) as.character(unclass(v)), classes = c("character", "tfl_r"), how = "unlist"))
  # (a method that is such a function itself: adjusted_means)
  m <- unlist(lapply(output$ard$analyses, function(a) if (is.character(a$method)) .method_call(a$method[1L])))
  txt <- unique(c(txt[grepl("(", txt, fixed = TRUE)], sprintf("%s()", m[!grepl("^\\(", m)])))
  d <- unique(do.call(rbind, lapply(txt, .needs_of)))
  if (is.null(d)) return(NULL)
  d <- d[!vapply(d$package, .needs_installed, NA), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  .check_rows(output_id = output_id, part = "program", item = paste("package", d$package),
              level = "error", message = paste0(.needs_text(d), ". The program stops without it."))
}
