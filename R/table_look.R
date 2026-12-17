# The table look the R template builders take (tflspec#1183 B1): the
# series' style_table.yml, tflspec_v1's (inst/series), is its one
# definition -- the builders do not write it again.  A builder's own header
# keeps its shape (its lines, its stub's heading); the pieces of the look it
# shares with every table come from here:
#   * `n`: the arm's count under its name, the `.values` cell of the
#     standard header's line 2 ("(N={n})");
#   * `count`: a count and its percent, the last (unconditioned) format of
#     `plan_cells(categorical = )` ("{n} ({p:.1f%})").
# Read once a session, when a builder first runs (never while the package
# is built: the registry's own defaults are values).

.table_look_cache <- new.env(parent = emptyenv())

.table_look <- function() {
  if (is.null(.table_look_cache$look)) {
    f <- system.file("series", "tflspec_v1", "templates", "style_table.yml", package = "tflspec")
    # (its `!series` values are its series' own)
    cards <- .series_resolve(.series_read_yaml(f)$content,
                             tfl_series_read("tflspec_v1", dir = system.file("series", package = "tflspec")),
                             list(), "tflspec_v1/style_table")
    card <- function(id, fn) {
      for (cd in cards) if (identical(cd$id, id)) return(cd[[fn]])
      .ard_stop(sprintf("%s: no card `id: %s` (%s).", f, id, fn))
    }
    hdr <- card("header", "plan_col_header")$header
    n <- NULL
    for (h in hdr) {
      if (identical(h$line, "2") && identical(h$cols, ".values")) n <- h$text
    }
    cat <- as.character(unlist(card("cells", "plan_cells")$categorical))
    if (!is.character(n) || length(n) != 1L || !length(cat)) {
      .ard_stop(sprintf("%s: the header's line 2 `.values` text and plan_cells(categorical = ).", f))
    }
    .table_look_cache$look <- list(n = n, count = cat[length(cat)])
  }
  .table_look_cache$look
}
