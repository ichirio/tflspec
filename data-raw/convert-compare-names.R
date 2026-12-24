# Report files with the old names of the control group and the groups compared,
# changed to the new ones (tflspec 2026-12-24, one name in every template):
#
#   t_hierarchy  risk_diff: true + risk_diff_arms: [A, B]   ref_group: B + compare: [A]
#   f_forest_hr  ref: B + comparison: A                     ref_group: B + compare: [A]
#   f_km         ref_group (as it was)
#
# A file of reports (spec/outputs/*.yml) is read as lines and written back
# as lines: its other lines, the order of its keys and its line ends stay as
# they are.  A report's `template:` block is where the names are looked for
# (the keys one step in, the same indent).  What it cannot decide it leaves
# and says: an f_forest_hr report with three or more groups and no
# `comparison` now needs `compare` (the groups are the data's: not read here).
#
#   Rscript data-raw/convert-compare-names.R <study folder or report file> ...
#
# convert_compare_names(lines): the converted lines (attribute "notes": what
# was left to the user).

.cn_flow <- function(x) {
  x <- trimws(x)
  x <- sub("^\\[", "", sub("\\]$", "", x))
  v <- trimws(strsplit(x, ",", fixed = TRUE)[[1L]])
  sub("^(['\"])(.*)\\1$", "\\2", v)
}
.cn_atom <- function(v) if (grepl("^[^][,{}#:'\"[:space:]]([^][,{}#:'\"]*[^][,{}#:'\"[:space:]])?$", v)) v else
  paste0("'", gsub("'", "''", v, fixed = TRUE), "'")

convert_compare_names <- function(lines) {
  out <- character()
  notes <- character()
  i <- 1L
  n <- length(lines)
  # (the template block: from `template:` to the next key of the report's own indent)
  t_at <- grep("^template:[[:space:]]*$", lines)
  if (!length(t_at)) return(structure(lines, notes = notes))
  from <- t_at[[1L]] + 1L
  to <- n
  nxt <- grep("^[A-Za-z_]", lines)
  nxt <- nxt[nxt > t_at[[1L]]]
  if (length(nxt)) to <- nxt[[1L]] - 1L
  blk <- lines[from:to]
  indent <- sub("^([[:space:]]*).*$", "\\1", blk[grepl("^[[:space:]]+[A-Za-z_]+:", blk)][1L])
  key <- function(k) grep(paste0("^", indent, k, ":"), blk)
  val <- function(l) trimws(sub("^[^:]+:", "", l))
  nm <- sub("^.*name:[[:space:]]*", "", blk[key("name")[1L]])
  keep <- rep(TRUE, length(blk))
  add <- list()   # position -> replacement lines
  set <- function(at, new) { keep[at] <<- FALSE; add[[as.character(at)]] <<- new }
  if (grepl("t_hierarchy", nm) || length(key("risk_diff_arms")) || length(key("risk_diff"))) {
    a <- key("risk_diff_arms")[1L]
    r <- key("risk_diff")[1L]
    if (!is.na(a)) {
      v <- val(blk[a])
      arms <- if (nzchar(v)) .cn_flow(v) else {
        # (a block list: the `- X` lines under it)
        k <- a + 1L
        got <- character()
        while (k <= length(blk) && grepl("^[[:space:]]+-[[:space:]]", blk[k])) {
          got <- c(got, sub("^[[:space:]]+-[[:space:]]*", "", blk[k])); keep[k] <- FALSE; k <- k + 1L
        }
        sub("^(['\"])(.*)\\1$", "\\2", trimws(got))
      }
      on <- is.na(r) || !grepl("^(false|no|FALSE)$", val(blk[r]))
      if (on && length(arms) == 2L) {
        set(a, c(paste0(indent, "ref_group: ", .cn_atom(arms[[2L]])), paste0(indent, "compare: [", .cn_atom(arms[[1L]]), "]")))
      } else if (!on) {
        keep[a] <- FALSE
      } else {
        notes <- c(notes, "risk_diff_arms is not two groups: left as it is")
      }
    }
    if (!is.na(r)) {
      if (!is.na(a) || grepl("^(false|no|FALSE)$", val(blk[r]))) keep[r] <- FALSE else
        notes <- c(notes, "risk_diff: true with no risk_diff_arms: write ref_group and compare by hand")
    }
  }
  if (grepl("f_forest_hr", nm) || length(key("comparison"))) {
    f <- key("ref")[1L]
    if (!is.na(f)) set(f, sub("^([[:space:]]*)ref:", "\\1ref_group:", blk[f]))
    cmp <- key("comparison")[1L]
    if (!is.na(cmp)) {
      v <- val(blk[cmp])
      set(cmp, paste0(indent, "compare: [", .cn_atom(sub("^(['\"])(.*)\\1$", "\\2", v)), "]"))
    } else if (grepl("f_forest_hr", nm)) {
      notes <- c(notes, "f_forest_hr with no comparison: with three or more groups write compare")
    }
  }
  new <- unlist(lapply(seq_along(blk), function(k) {
    if (keep[k]) blk[k] else add[[as.character(k)]]
  }), use.names = FALSE)
  structure(c(lines[seq_len(from - 1L)], new, if (to < n) lines[(to + 1L):n]), notes = notes)
}

convert_compare_names_file <- function(f) {
  raw <- readBin(f, "raw", file.size(f))
  crlf <- any(raw == as.raw(13L))
  x <- readLines(f, warn = FALSE, encoding = "UTF-8")
  y <- convert_compare_names(x)
  notes <- attr(y, "notes")
  if (!identical(as.character(y), x)) {
    con <- file(f, "wb")
    on.exit(close(con))
    writeLines(enc2utf8(as.character(y)), con, sep = if (crlf) "\r\n" else "\n", useBytes = TRUE)
    message("changed ", f)
  }
  for (m in notes) message("  ", f, ": ", m)
  invisible(notes)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  for (a in args) {
    fs <- if (dir.exists(a)) list.files(a, "[.]yml$", recursive = TRUE, full.names = TRUE) else a
    fs <- fs[!grepl("/series/", fs)]
    for (f in fs) convert_compare_names_file(f)
  }
}
