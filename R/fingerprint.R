# One rule for the text of a fingerprint (#954): the same definition gives
# the same md5 on every platform, in every locale and at every console
# width.  Before, the ARD fingerprint was the md5 of print()'s output,
# written in text mode: Windows wrote \r\n where Linux wrote \n, print()
# wrapped at getOption("width"), and printed non-ASCII text by the locale.
#
# - The text is written by .fp_lines(), never by print(): one line a value,
#   each string quoted and escaped, numbers with 15 significant digits.
# - The md5 is of the text's UTF-8 bytes, its lines joined by \n
#   (.fp_md5()), written as bytes, not in text mode.
# - A file is hashed with its line ends as \n (.fp_file_md5()): a study's
#   function file checked out as CRLF or LF is the same file.
# - A path is written with `/` (.fp_path()): `R\fns.R` and `R/fns.R` are the
#   same file.
# Sorting is the caller's, with method = "radix" (the C locale's order).

# The lines of a value: `name: <kind> <values>` for a vector, `name: list
# <n>` then its elements and `end` for a list (a data frame's columns, in
# order).  Names count; attributes other than names do not.
.fp_lines <- function(x, name = "") {
  head <- if (nzchar(name)) paste0(.fp_str(name), ": ") else ""
  if (is.null(x)) return(paste0(head, "NULL"))
  if (is.factor(x)) x <- as.character(x)
  if (is.list(x)) {
    nm <- names(x) %||% rep("", length(x))
    nm[is.na(nm)] <- ""
    return(c(paste0(head, "list ", length(x)),
             unlist(lapply(seq_along(x), function(i) .fp_lines(x[[i]], nm[[i]])),
                    use.names = FALSE),
             "end"))
  }
  # (a function or an environment: its kind only, as it has no text)
  if (is.function(x) || is.environment(x)) return(paste0(head, "<", typeof(x), ">"))
  if (is.object(x) || !is.atomic(x)) x <- as.character(x)
  kind <- if (is.character(x)) "chr" else if (is.logical(x)) "lgl"
          else if (is.integer(x)) "int" else if (is.numeric(x)) "num" else "chr"
  vals <- .fp_values(x)
  nm <- names(x)
  if (!is.null(nm)) {
    nm[is.na(nm)] <- ""
    vals <- paste0(.fp_str(nm), "=", vals)
  }
  paste0(head, kind, " ", length(x), if (length(x)) " ", paste(vals, collapse = " "))
}

# each element of an atomic vector as text, NA as NA
.fp_values <- function(x) {
  out <- if (is.character(x)) .fp_str(x)
         else if (is.logical(x)) ifelse(x, "TRUE", "FALSE")
         else if (is.integer(x)) as.character(x)
         else if (is.numeric(x)) sprintf("%.15g", x)
         else .fp_str(as.character(x))
  # (NaN keeps its own text: sprintf() writes it "NaN")
  out[is.na(x) & !(is.double(x) & is.nan(x))] <- "NA"
  out
}

# a string quoted, in UTF-8, its line ends as \n, and \ " newline, CR and
# tab escaped (one value is one line)
.fp_str <- function(s) {
  s <- gsub("\r\n", "\n", enc2utf8(as.character(s)), fixed = TRUE)
  s <- gsub("\\", "\\\\", s, fixed = TRUE)
  s <- gsub("\"", "\\\"", s, fixed = TRUE)
  s <- gsub("\n", "\\n", s, fixed = TRUE)
  s <- gsub("\r", "\\r", s, fixed = TRUE)
  s <- gsub("\t", "\\t", s, fixed = TRUE)
  paste0("\"", s, "\"")
}

# a path as the fingerprint writes it: `/` for `\`
.fp_path <- function(p) gsub("\\", "/", p, fixed = TRUE)

# The md5 of lines: their UTF-8 bytes joined by \n, a \n at the end.
# (md5sum() reads a file: one file of the session's, written over each time
# -- a file made and deleted for every report made a study's open slow)
.fp_md5 <- function(lines) {
  txt <- paste0(paste(gsub("\r\n", "\n", enc2utf8(lines), fixed = TRUE), collapse = "\n"), "\n")
  .fp_bytes_md5(charToRaw(txt))
}

# The md5 of a file with its line ends as \n (CRLF and LF the same file);
# NA for what cannot be read as a file (a folder), as md5sum() gave
.fp_file_md5 <- function(path) {
  if (dir.exists(path)) return(NA_character_)
  b <- tryCatch(readBin(path, "raw", file.size(path)), error = function(e) NULL)
  if (is.null(b)) return(NA_character_)
  n <- length(b)
  if (n > 1L) {
    cr <- which(b[-n] == as.raw(13L) & b[-1L] == as.raw(10L))
    if (length(cr)) b <- b[-cr]
  }
  .fp_bytes_md5(b)
}

# .fp_file_md5() read once while the file is unchanged (its size and its
# mtime to the fraction of a second): a study's source files are hashed for
# each of its reports, and reading them again for each made an open slow
.fp_file_md5_kept <- function(path) {
  inf <- file.info(path, extra_cols = FALSE)
  key <- paste(format(as.numeric(inf$mtime), digits = 17), inf$size)
  id <- normalizePath(path, "/", mustWork = FALSE)
  hit <- .fp_file_md5_memo[[id]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$md5)
  md5 <- .fp_file_md5(path)
  assign(id, list(key = key, md5 = md5), envir = .fp_file_md5_memo)
  md5
}
.fp_file_md5_memo <- new.env(parent = emptyenv())

.fp_bytes_md5 <- function(bytes) {
  # (R 4.5 and later hash the bytes themselves: a file written and read for
  # each md5 took milliseconds on Windows, seconds for a study)
  if (.md5_of_bytes()) return(unname(tools::md5sum(bytes = bytes)))
  f <- .hash_memo$path
  if (is.null(f)) f <- .hash_memo$path <- tempfile("tflspec-hash-")
  writeBin(bytes, f)
  unname(tools::md5sum(f))
}
.hash_memo <- new.env(parent = emptyenv())

# Does this R's md5sum() take the bytes (`bytes =`, R 4.5)?
.md5_of_bytes <- function() {
  if (is.null(.hash_memo$bytes)) .hash_memo$bytes <- "bytes" %in% names(formals(tools::md5sum))
  .hash_memo$bytes
}
