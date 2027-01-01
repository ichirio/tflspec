
# A name made safe as a file name: any character but a letter, a digit, '.',
# '_' or '-' becomes '_' (F-14.2.1 stays as is).  The one rule: the ARD
# writer and its reader, a plot's files, an ARD program's name.  Internal;
# tflplanner reads it (R/tflplanner_exports.R).
.file_safe <- function(x) gsub("[^A-Za-z0-9._-]", "_", x)

# A string as an R string literal in generated code: the one quoter
# (tflspec#1179 E1).  `"` and `\` are escaped, a control character too; NA
# is NA.  A letter beyond ASCII stays as it is where R runs in UTF-8 (the
# code stays readable); in another locale base R would write it as
# <U+30C6>, which R does not read back, so it is written テ there.
# A text as comment lines: a line break in it (a label written with "\n") makes
# lines, each with its "# ", so the comment never lets text out as code.  No
# break: "# " and the text, as paste("#", text) wrote it
.as_comment <- function(text, lead = "# ") {
  y <- unlist(strsplit(as.character(text), "\r?\n"), use.names = FALSE)
  if (!length(y)) y <- ""
  paste0(lead, y)
}

q <- function(x) {
  x <- enc2utf8(as.character(x))
  out <- encodeString(x, quote = '"')
  if (isTRUE(l10n_info()[["UTF-8"]])) return(out)
  wide <- which(!is.na(x) & grepl("[^ -~\t\n\r]", x, useBytes = TRUE))
  out[wide] <- vapply(x[wide], .q_ascii, "", USE.NAMES = FALSE)
  out
}

# One string as an ASCII R literal: a character beyond ASCII as \uXXXX
# (\UXXXXXXXX beyond the BMP)
.q_ascii <- function(s) {
  one <- vapply(utf8ToInt(s), function(k) {
    if (k > 0xFFFF) return(sprintf("\\U%08x", k))
    if (k > 127L) return(sprintf("\\u%04x", k))
    e <- encodeString(intToUtf8(k), quote = '"')
    substr(e, 2L, nchar(e) - 1L)
  }, "")
  paste0('"', paste(one, collapse = ""), '"')
}

# Code for a (named) vector; numbers stay unquoted.
vec_code <- function(x, width = 70) {
  num <- is.numeric(x)
  vals <- if (num) format(x, trim = TRUE) else q(x)
  items <- if (!is.null(names(x))) paste(q(names(x)), "=", vals) else vals
  one <- paste0("c(", paste(items, collapse = ", "), ")")
  if (nchar(one) <= width) return(one)
  paste0("c(\n  ", paste(items, collapse = ",\n  "), "\n)")
}

# A one-cell text template ("{rate:.1f}% ({x}/{n})") as the R code that
# makes it from columns: paste0(fmt_num(rate, 1), "% (", x, "/", n, ")").
# The tokens are the plan cells' notation (.cell_tokens()): `{col}` the
# column as it is, `{col:.1f}` the column with that many decimals by the
# study's rounding (fmt_num(), a study helper).  `known` are the columns
# the template may name; `what` names its owner in a stop ("the rate step
# (rt)"), `key` the argument.  A line break in the template is a line break in the label.
.cell_template_code <- function(tpl, known, what, key = "label_cell") {
  # (a typed \n is a line break too: a one-line field cannot hold a real one)
  tpl <- gsub("\\n", "\n", as.character(tpl), fixed = TRUE)
  re <- "[{][^{}]+[}]"
  toks <- .cell_tokens(tpl)
  lits <- regmatches(tpl, gregexpr(re, tpl), invert = TRUE)[[1L]]
  nms <- vapply(toks, `[[`, "", "name")
  bad <- setdiff(nms, known)
  if (length(bad)) {
    stop(sprintf("%s of %s: %s is not one of its columns; write %s (a format as {%s:.1f}).",
                 key, what, paste0("{", bad, "}", collapse = ", "), paste0("{", known, "}", collapse = ", "),
                 known[1L]), call. = FALSE)
  }
  parts <- character()
  for (i in seq_along(toks)) {
    if (nzchar(lits[i])) parts <- c(parts, q(lits[i]))
    sp <- toks[[i]]$spec
    if (is.null(sp)) {
      parts <- c(parts, nms[i])
    } else {
      d <- regmatches(sp, regexec("^[.]([0-9]{1,2})f$", sp))[[1L]]
      if (!length(d)) {
        stop(sprintf("%s of %s: {%s:%s} -- a format is .<decimals>f ({%s:.1f}).",
                     key, what, nms[i], sp, nms[i]), call. = FALSE)
      }
      parts <- c(parts, sprintf("fmt_num(%s, %s)", nms[i], as.integer(d[2L])))
    }
  }
  if (length(lits) > length(toks) && nzchar(lits[length(lits)])) parts <- c(parts, q(lits[length(lits)]))
  if (!length(parts)) return(q(""))
  if (length(parts) == 1L && (startsWith(parts, "\"") || startsWith(parts, "fmt_num("))) return(parts)
  sprintf("paste0(%s)", paste(parts, collapse = ", "))
}

indent <- function(x, n = 2) {
  x <- unlist(strsplit(paste(x, collapse = "\n"), "\n", fixed = TRUE))
  paste0(strrep(" ", n), x)
}

is_num_string <- function(x) !is.na(suppressWarnings(as.numeric(x)))

pp_shape_code <- function(x, default) {
  if (is.null(x) || is.na(x) || x == "") x <- default
  if (is_num_string(x)) return(as.numeric(x))
  if (!x %in% names(pp_shape_names)) stop("Unknown shape: ", x, call. = FALSE)
  unname(pp_shape_names[x])
}

# ---- context ---------------------------------------------------------------

# ---- data access --------------------------------------------------------------

pp_ds_name <- function(ds) tolower(ds)

# ---- colours -------------------------------------------------------------------

# ---- theme -----------------------------------------------------------------------

section <- function(title) {
  head <- paste("# ----", title, "")
  paste0(head, strrep("-", max(3L, 78L - nchar(head))))
}
