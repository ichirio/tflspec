# ============================================================================
#  Text files as UTF-8, whatever the session's locale (#1054)
# ----------------------------------------------------------------------------
#  The package's files (inst/spec/schema.yml, its templates, its catalogs)
#  and the study's (spec/, ai/) are UTF-8, and some hold Japanese text.  A
#  connection opened with an `encoding` (what yaml::read_yaml() and
#  read.csv(fileEncoding =) do) converts the text to the session's locale:
#  outside a UTF-8 locale (a plain Linux container's C locale, a Windows
#  code page) the conversion fails and the file is read cut short.  So every
#  read takes the bytes as they are and marks them UTF-8 (readLines(encoding
#  = "UTF-8")), and every write writes UTF-8 bytes (useBytes = TRUE).  The
#  rule: R/ reads YAML with .yaml_read() (or .yaml_read_file()), a CSV with
#  .csv_read(), and writes YAML with .yaml_write(), a CSV with .csv_write() --
#  never yaml::read_yaml(), yaml::write_yaml(), utils::read.csv(),
#  utils::write.csv() or a `fileEncoding` (a test keeps it).
# ============================================================================

# A file's lines, as UTF-8 (a byte-order mark dropped)
.read_utf8 <- function(path) {
  x <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(x)) x[1L] <- sub("^\ufeff", "", x[1L])
  x
}

# yaml::read_yaml(), the file read as UTF-8 (handlers and yaml.load()'s other
# arguments as read_yaml() takes them)
.yaml_read <- function(path, ...) {
  yaml::yaml.load(paste(.read_utf8(path), collapse = "\n"), error.label = path, ...)
}

# writeLines(lines, path) as UTF-8 bytes, each line ended by "\n" on every
# system (writeLines() to a path opens the file as text, which ends each line
# "\r\n" on Windows: a file that came with "\n" would come back changed)
.write_utf8_lf <- function(lines, path) {
  lines <- enc2utf8(as.character(lines))  # (first: they may be read from the file)
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
  invisible(path)
}

# yaml::write_yaml(), written as UTF-8 (yaml::as.yaml()'s arguments)
.yaml_write <- function(x, path, ...) {
  txt <- sub("\n$", "", enc2utf8(yaml::as.yaml(x, ...)))
  .write_utf8_lf(txt, path)
  invisible(path)
}

# utils::read.csv(), the file read as UTF-8 (a byte-order mark dropped; a
# file with no lines stops, as read.csv() does)
.csv_read <- function(path, ...) {
  x <- .read_utf8(path)
  if (!length(x)) stop("no lines available in input", call. = FALSE)
  utils::read.csv(text = x, encoding = "UTF-8", ...)
}

# utils::write.csv(x, path, row.names = FALSE, na = na), written as UTF-8:
# write.csv() writes a character the locale has not got as <U+65E5>, whatever
# its fileEncoding.  A text or factor column quoted ("" for a quote in it), a
# number or a logical as R prints it (15 digits), any other column format()ted;
# a missing value `na`, unquoted
.csv_write <- function(x, path, na = "NA") {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  q <- function(v) paste0('"', gsub('"', '""', enc2utf8(as.character(v)), fixed = TRUE), '"')
  cols <- lapply(x, function(v) {
    out <- if (is.character(v) || is.factor(v)) q(v) else if (is.numeric(v) || is.logical(v)) {
      as.character(v)
    } else {
      format(v)
    }
    out[is.na(v)] <- na
    out
  })
  lines <- paste(q(names(x)), collapse = ",")
  if (nrow(x)) lines <- c(lines, do.call(paste, c(unname(cols), sep = ",")))
  .write_utf8_lf(lines, path)
  invisible(path)
}
