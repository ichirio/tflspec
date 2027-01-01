# A report made and its RTF read back as rows of cells (test-pooled-group.R,
# test-crossover.R)

# the RTF of a report: its rows' cells, or the message it stops with
pg_run <- function(d, lines, id = "PG-1") {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), lines), f)
  on.exit(unlink(f))
  p <- tryCatch(suppressWarnings(suppressMessages(tfl_run_output(f, dir = d))), error = function(e) conditionMessage(e))
  if (!file.exists(p)) return(list(stop = p))
  s <- paste(readLines(p, warn = FALSE), collapse = "\n")
  rows <- regmatches(s, gregexpr("\\\\trowd[\\s\\S]*?\\\\row\\b", s, perl = TRUE))[[1L]]
  cells <- lapply(rows, function(r) {
    x <- strsplit(r, "\\\\cell(?![a-z])", perl = TRUE)[[1L]]
    x <- gsub("\\\\u-?[0-9]+ ?\\??", " ", x)
    trimws(gsub("\\s+", " ", gsub("[{} ]", " ", gsub("\\\\'[0-9a-f]{2}|\\\\~|\\\\[a-z]+-?[0-9]* ?", " ", x))))
  })
  list(rows = cells, text = s)
}
# the value cells of the row whose first cell is `label`
pg_row <- function(x, label) {
  hit <- Filter(function(r) identical(r[1L], label), x$rows)
  if (length(hit)) gsub(" +", " ", hit[[1L]][-c(1L, length(hit[[1L]]))])
}
