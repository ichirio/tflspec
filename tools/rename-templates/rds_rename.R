# rds_rename.R <map-now.tsv> <file.rds>...
# Rewrites the template names inside R objects saved as rds fixtures, with the
# rules rename.py uses on text: a name only a series template has, anywhere in
# a string or a name; a name that is something else too (forest_hr,
# km_simple), only as <series>/<name>; a removed one, reported.
a <- commandArgs(TRUE)
m <- utils::read.delim(a[1], header = FALSE, col.names = c("old", "new", "kind"), stringsAsFactors = FALSE)
m <- m[order(-nchar(m$old)), ]
W <- "A-Za-z0-9_"
pat <- function(o) sprintf("(?<![%s])%s(?![%s])", W, o, W)
counts <- setNames(integer(nrow(m)), m$old)
ambig <- character()
fix <- function(s) {
  if (!length(s)) return(s)
  for (i in seq_len(nrow(m))) {
    o <- m$old[i]; n <- m$new[i]
    hit <- grepl(pat(o), s, perl = TRUE)
    if (!any(hit, na.rm = TRUE)) next
    if (m$kind[i] == "unique") {
      counts[o] <<- counts[o] + sum(lengths(regmatches(s, gregexpr(pat(o), s, perl = TRUE))))
      s <- gsub(pat(o), n, s, perl = TRUE)
    } else if (m$kind[i] == "collide") {
      sp <- sprintf("((?:tflspec_v1|tflspec_test)/)%s(?![%s])", o, W)
      k <- sum(lengths(regmatches(s, gregexpr(sp, s, perl = TRUE))))
      counts[o] <<- counts[o] + k
      s <- gsub(sp, paste0("\\1", n), s, perl = TRUE)
      left <- s[grepl(pat(o), s, perl = TRUE) & !is.na(s)]
      ambig <<- c(ambig, paste(o, unique(substr(left, 1, 120))))
    } else {
      left <- s[grepl(pat(o), s, perl = TRUE) & !is.na(s)]
      ambig <<- c(ambig, paste(o, unique(substr(left, 1, 120))))
    }
  }
  s
}
walk <- function(x) {
  at <- attributes(x)
  if (is.character(x)) x[] <- fix(x)
  else if (is.list(x)) {
    for (j in seq_along(x)) if (!is.null(x[[j]])) x[[j]] <- walk(x[[j]])
  } else if (is.environment(x) || is.function(x)) return(x)
  if (!is.null(at)) {
    for (k in names(at)) {
      if (k %in% c("names", "row.names", "dimnames", "levels") || !is.null(at[[k]]))
        at[[k]] <- if (k == "row.names" && is.integer(at[[k]])) at[[k]] else walk(at[[k]])
    }
    attributes(x) <- at
  }
  x
}
for (f in a[-1]) {
  ambig <- character()
  x <- readRDS(f)
  y <- walk(x)
  for (s in unique(ambig)) cat("AMBIG", f, sub(" .*", "", s), sub("^\\S+ ", "", s), "\n")
  if (!identical(x, y)) {
    saveRDS(y, f)
    cat("CHANGED", f, "\n")
  }
}
for (o in names(counts)) if (counts[o]) cat("COUNT", o, counts[o], "\n")
