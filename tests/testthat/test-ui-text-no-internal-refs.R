# The texts the app shows carry no internal reference: no requirement or
# story ID (SR0237, ST0012), no canon note (any case), no dated master-copy
# note (\u6b63\u672c then a date: 2026-11-16 or 11-16), no full date
# (2026-11-16); the word \u6b63\u672c alone is ordinary Japanese.  Every
# text the app gets from tflspec is read here, field by field:
# tfl_schema()'s help / description / label, tfl_arg_defs()'s labels, help
# and description (every function, data, analysis and every
# series template), the series' descriptions, tfl_spec_columns()'s
# description, arg_tiers.csv and the old forms' messages.  A field that
# holds a value rather than a sentence (example, sample, default, values,
# choices ...) is not read: a date there is a value.

ui_ref_pattern <- "SR[0-9]{4}|ST[0-9]{4}|(?i:canon)|\u6b63\u672c\\s?(20[0-9]{2}-)?[0-9]{2}-[0-9]{2}|20[0-9]{2}-[0-9]{2}-[0-9]{2}"

# the text fields of a tfl_arg_defs() table
ui_defs_fields <- c("label_en", "label_ja", "help_en", "help_ja", "description")

ui_texts <- function() {
  rows <- list()
  add <- function(field, x) {
    x <- unlist(x, use.names = FALSE)
    x <- x[is.character(x) & !is.na(x) & nzchar(x)]
    if (length(x)) rows[[length(rows) + 1L]] <<- data.frame(field = field, text = x)
  }
  sch <- tfl_schema()
  for (fn in names(sch)) {
    for (a in names(sch[[fn]]$args)) {
      for (k in c("help", "description", "label")) add(paste0("tfl_schema() ", fn, " ", a, " ", k), sch[[fn]]$args[[a]][[k]])
    }
  }
  defs <- function(where, d) {
    if (!is.data.frame(d)) return()
    for (k in intersect(ui_defs_fields, names(d))) {
      for (i in seq_len(nrow(d))) add(paste(where, d$name[i], k), d[[k]][i])
    }
  }
  for (fn in c(names(sch), "data", "analysis")) {
    defs(paste0("tfl_arg_defs(fn = \"", fn, "\")"), tryCatch(tfl_arg_defs(fn = fn), error = function(e) NULL))
  }
  for (sr in tfl_series_list()$name) {
    dir <- file.path(tfl_series_dir(sr), "templates")
    for (tn in sub("[.]ya?ml$", "", list.files(dir, "[.]ya?ml$"))) {
      tp <- paste0(sr, "/", tn)
      defs(paste0("tfl_arg_defs(template = \"", tp, "\")"), tryCatch(tfl_arg_defs(template = tp), error = function(e) NULL))
    }
    docs <- tfl_series_read(sr)$descriptions
    for (k in names(docs)) add(paste("series", sr, "descriptions", k), docs[[k]])
  }
  sc <- tfl_spec_columns()
  for (i in seq_len(nrow(sc))) add(paste("tfl_spec_columns()", sc[[1L]][i], "description"), sc$description[i])
  tiers <- utils::read.csv(system.file("spec", "arg_tiers.csv", package = "tflspec"), stringsAsFactors = FALSE)
  for (k in names(tiers)) add(paste("arg_tiers.csv", k), tiers[[k]])
  # (the old forms' messages: `was` and `instead`; `canon` is the reference)
  of <- .old_forms()
  for (k in c("was", "instead")) for (i in seq_len(nrow(of))) add(paste(".old_forms()", of$id[i], k), of[[k]][i])
  do.call(rbind, rows)
}

test_that("no text the app shows carries an internal reference (ID, canon, dated note)", {
  tx <- ui_texts()
  expect_gt(nrow(tx), 1000L)
  bad <- tx[grepl(ui_ref_pattern, tx$text, perl = TRUE), , drop = FALSE]
  expect(nrow(bad) == 0L,
         paste0("internal references in UI text:\n", paste0("  ", bad$field, ": ", bad$text, collapse = "\n")))
})
