# A SPEC file's YAML tags: the ones tflspec reads (!r, !unset, !series,
# !study, !fixed) and no others (SR1362).  The yaml package drops a tag it
# has no handler for and keeps the value -- `total_label: !R toupper('all')`
# then reads as the text, `!unsett` as the value under it -- so a typo in a
# tag changed a SPEC without a word.  .yaml_tags_check() reads the file's
# lines before the YAML is read: a tag at the start of a value (after `key:`,
# `-`, `[`, `{`, `,`), not in a quoted text, a comment or a block text.
# The file's spec_version / packages: stamp (the file written by a newer
# tflspec) is kept for the messages of the stop (.yaml_newer_note()).

.yaml_known_tags <- c("r", "unset", "series", "study", "fixed")

# The tags of `txt` (the file's lines joined) tflspec does not read:
# a data frame (line, tag)
.yaml_tags_unknown <- function(txt) {
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  line <- integer()
  tag <- character()
  block <- -1L
  open <- -1L
  tag_re <- "!([A-Za-z][A-Za-z0-9_.#-]*)"
  for (i in seq_along(lines)) {
    ln <- sub("\r$", "", lines[[i]])
    ind <- nchar(sub("^( *).*$", "\\1", ln))
    if (block >= 0L) {
      if (!nzchar(trimws(ln)) || ind > block) next
      block <- -1L
    }
    # (a line deeper than the key of a text that began on a line above is
    # that text's continuation -- yaml folds a long condition at about 80
    # columns -- and no tag, whatever its first characters are)
    if (open >= 0L && nzchar(trimws(ln))) {
      if (ind > open) next
      open <- -1L
    }
    if (nzchar(trimws(ln)) && !grepl("^\\s*#", ln)) {
      head <- sub("^\\s*(-\\s+)*", "", ln)
      key <- regmatches(head, regexpr("^[^\\s\\[\\]{},#!'\"|>-][^#]*?:(\\s+|$)", head, perl = TRUE))
      val <- if (length(key)) substring(head, nchar(key) + 1L) else head
      if (nzchar(trimws(val)) && !grepl("^\\s*[\\[{|>#]", val) &&
          (length(key) || grepl("^\\s*-\\s", ln))) {
        open <- if (length(key)) nchar(ln) - nchar(head) else ind
      }
    }
    if (!grepl("!", ln, fixed = TRUE)) {
      if (grepl("[|>][-+0-9]*\\s*$", ln)) block <- ind
      next
    }
    # (quoted texts and comments are not looked at)
    s <- gsub("\"([^\"\\\\]|\\\\.)*\"|'[^']*'", "\"\"", ln, perl = TRUE)
    s <- sub("(^|\\s)#.*$", "", s, perl = TRUE)
    if (grepl("[|>][-+0-9]*\\s*$", s)) block <- ind
    rest <- sub("^\\s*(-\\s+)*([^\\s\\[\\]{},#!'\"][^#]*?:\\s+)?", "", s, perl = TRUE)
    found <- character()
    if (startsWith(rest, "!")) {
      # (the tag of the value; what follows it is the value's own text)
      m <- regmatches(rest, regexec(paste0("^", tag_re), rest))[[1L]]
      if (length(m)) found <- m[2L]
    } else if (grepl("^[\\[{]", rest)) {
      # (a flow list or map: a tag after `[`, `{`, `,` or `key:`)
      hits <- gregexpr(paste0("[\\[{,:]\\s*", tag_re), rest, perl = TRUE)
      found <- sub(paste0("^[\\[{,:]\\s*!"), "", regmatches(rest, hits)[[1L]])
    }
    found <- found[!found %in% .yaml_known_tags]
    if (length(found)) {
      line <- c(line, rep(i, length(found)))
      tag <- c(tag, found)
    }
  }
  data.frame(line = line, tag = tag, stringsAsFactors = FALSE)
}

# The sentence a file written by a newer tflspec gets (SR0015's, with the
# version that wrote it); "" when the file is not newer than this tflspec.
# `txt`: the file's text.
.yaml_newer_note <- function(txt) {
  sv <- regmatches(txt, regexec("(?m)^spec_version:\\s*([0-9]+)", txt, perl = TRUE))[[1L]]
  if (length(sv) && as.integer(sv[2L]) > .spec_version) {
    return(sprintf("This file is of spec_version %s; this tflspec reads up to %d. Update tflspec.",
                   sv[2L], .spec_version))
  }
  pk <- regmatches(txt, regexec("(?m)^packages:\\s*\\n(?:[ ]+[A-Za-z0-9_.]+:[^\\n]*\\n)*?[ ]+tflspec:\\s*['\"]?([0-9][0-9.]*)",
                                txt, perl = TRUE))[[1L]]
  if (!length(pk)) return("")
  have <- tryCatch(.pkg_version("tflspec"), error = function(e) NULL)
  if (!is.null(have) &&
      tryCatch(package_version(pk[2L]) > have, error = function(e) FALSE)) {
    return(sprintf("This file was written with tflspec %s; you have %s. Update tflspec.", pk[2L], have))
  }
  ""
}

# What the files read last say of their version: basename -> the note, for
# the key stops (.spec_keys_stop()) of those files
.yaml_newer_state <- new.env(parent = emptyenv())

# the note kept for the file `f` of a key stop: "" none
.yaml_newer_text <- function(f) {
  n <- if (is.character(f) && length(f) == 1L && !is.na(f)) get0(basename(f), .yaml_newer_state)
  if (is.character(n) && length(n) == 1L && nzchar(n)) n else character()
}

# The file `path`'s text `txt`: an unknown tag stops, naming the file, the
# line and the tag, what to write, and (a file written by a newer tflspec)
# the update sentence.  The note is kept for the key stops of the file.
.yaml_tags_check <- function(txt, path = "") {
  note <- .yaml_newer_note(txt)
  assign(basename(path), note, envir = .yaml_newer_state)
  bad <- .yaml_tags_unknown(txt)
  if (!nrow(bad)) return(invisible(txt))
  one <- sprintf("line %d: `!%s`", bad$line, bad$tag)
  stop(sprintf(paste0("%s: %s a YAML tag tflspec does not read: %s. The tags are `!r` (R code), ",
                      "`!unset`, `!series`, `!study` and `!fixed`; a text that starts with `!` is ",
                      "written in quotes.%s"),
               if (nzchar(path)) path else "YAML", if (nrow(bad) == 1L) "there is" else "there are",
               paste(one, collapse = ", "), if (nzchar(note)) paste0("\n", note) else ""),
       call. = FALSE)
}

# A SPEC file read with its tags checked.  (Not .yaml_read() itself: the
# written programs carry that one, and what it calls, in their helpers.)
.yaml_read_spec <- function(path, ...) {
  .yaml_tags_check(paste(.read_utf8(path), collapse = "\n"), path)
  .yaml_read(path, ...)
}
