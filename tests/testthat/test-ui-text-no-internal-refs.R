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
# choices ...) is not read: a date there is a value.  The messages a user
# reads are read too: the text of every stop, warning and check row in R/,
# and the check rows of the fixture studies.

# A plan's names are internal too: a work item (B-5), a design note
# (spec-keys-v2, OBJECTS.md), a section of the spec or the plan (spec 1-10,
# plan 23).
ui_ref_pattern <- paste0(
  "SR[0-9]{4}|ST[0-9]{4}|(?i:canon)|\u6b63\u672c\\s?(20[0-9]{2}-)?[0-9]{2}-[0-9]{2}|20[0-9]{2}-[0-9]{2}-[0-9]{2}",
  "|\\bB-[0-9]+\\b|spec-keys-v[0-9]|\\b(OBJECTS|PRINCIPLES)[.]md\\b|\\bspec [0-9]+-[0-9]+|\\bplan [0-9]+\\b")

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
  # (the old forms' messages: `was` and `instead`; `canon`, the rule, is
  # never shown, but holds no reference either)
  of <- .old_forms()
  for (k in c("was", "instead", "canon")) for (i in seq_len(nrow(of))) add(paste(".old_forms()", of$id[i], k), of[[k]][i])
  do.call(rbind, rows)
}

test_that("no text the app shows carries an internal reference (ID, canon, dated note)", {
  tx <- ui_texts()
  expect_gt(nrow(tx), 1000L)
  bad <- tx[grepl(ui_ref_pattern, tx$text, perl = TRUE), , drop = FALSE]
  expect(nrow(bad) == 0L,
         paste0("internal references in UI text:\n", paste0("  ", bad$field, ": ", bad$text, collapse = "\n")))
})

# ---- the messages: stops, warnings and check rows -------------------------------

# The functions whose text arguments a user reads: the stops and warnings,
# the check rows' builders (tfl_check_spec(): .check_rows() through `add`,
# a key's row, an ADaM row's `add_d`) and the old forms' stop
ui_msg_fns <- c("stop", "warning", "message", ".ard_stop", ".old_form_stop", "add", "add_d",
                ".check_rows", ".spec_keys_rows", "row", "note", "blank_note")

# Every string literal inside a call of `fns` in the R files of `dir`
ui_msg_literals <- function(dir, fns = ui_msg_fns) {
  rows <- list()
  for (f in list.files(dir, "[.][Rr]$", full.names = TRUE)) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    calls <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% fns, , drop = FALSE]
    strs <- pd[pd$token == "STR_CONST", , drop = FALSE]
    for (i in seq_len(nrow(calls))) {
      e <- pd[pd$id == pd$parent[pd$id == calls$parent[i]], , drop = FALSE]
      after <- strs$line1 > e$line1 | (strs$line1 == e$line1 & strs$col1 >= e$col1)
      before <- strs$line2 < e$line2 | (strs$line2 == e$line2 & strs$col2 <= e$col2)
      s <- strs[after & before, , drop = FALSE]
      if (nrow(s)) {
        rows[[length(rows) + 1L]] <- data.frame(field = paste0(basename(f), ":", s$line1, " ", calls$text[i]),
                                                text = s$text)
      }
    }
  }
  unique(do.call(rbind, rows))
}

test_that("no message a user reads (stop, warning, check row) carries an internal reference", {
  dir <- test_path("..", "..", "R")
  skip_if_not(dir.exists(dir), "the package's R files (a source tree)")
  tx <- ui_msg_literals(dir)
  expect_gt(nrow(tx), 1000L)
  bad <- tx[grepl(ui_ref_pattern, tx$text, perl = TRUE), , drop = FALSE]
  expect(nrow(bad) == 0L,
         paste0("internal references in messages:\n", paste0("  ", bad$field, ": ", bad$text, collapse = "\n")))
})

test_that("the check rows of the fixture studies carry no internal reference", {
  skip_on_cran()
  d <- ep_study(withr::local_tempdir())
  src <- withr::local_tempdir()
  file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), src, recursive = TRUE)
  for (s in c(d, file.path(src, "spec-yaml"))) {
    r <- suppressWarnings(suppressMessages(tfl_check_spec(s)))
    expect_s3_class(r, "data.frame")
    tx <- unlist(r[intersect(c("message", "fix"), names(r))], use.names = FALSE)
    bad <- tx[!is.na(tx) & grepl(ui_ref_pattern, tx, perl = TRUE)]
    expect(length(bad) == 0L, paste0("internal references in check rows:\n", paste0("  ", bad, collapse = "\n")))
  }
})

# A generated program is read by its users too: a comment line it writes
# (a string literal that starts with "#") names no issue (#123) and carries
# no other internal reference.
test_that("no comment a generated program carries has an internal reference", {
  dir <- test_path("..", "..", "R")
  skip_if_not(dir.exists(dir), "the package's R files (a source tree)")
  rows <- list()
  for (f in list.files(dir, "[.][Rr]$", full.names = TRUE)) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"))
    s <- pd[pd$token == "STR_CONST" & grepl("^[\"']#( |-|[\"']|$)", pd$text), , drop = FALSE]
    if (nrow(s)) rows[[length(rows) + 1L]] <- data.frame(field = paste0(basename(f), ":", s$line1), text = s$text)
  }
  tx <- do.call(rbind, rows)
  expect_gt(nrow(tx), 50L)
  bad <- tx[grepl(paste0(ui_ref_pattern, "|#[0-9]{3,}\\b"), tx$text, perl = TRUE), , drop = FALSE]
  expect(nrow(bad) == 0L,
         paste0("internal references in generated program comments:\n",
                paste0("  ", bad$field, ": ", bad$text, collapse = "\n")))
})

# ---- the shipped documents: help pages, README, articles, template comments ----------

# (a date in an example is a value: the full-date alternative is left out for the
# help pages, the README and the articles; the template comments read all)
ui_doc_pattern <- paste0(ui_ref_pattern, "|tfl_dev|(tflspec|rtfreporter|tflplanner)#[0-9]+")
ui_doc_pattern_nodate <- sub("|20[0-9]{2}-[0-9]{2}-[0-9]{2}", "", ui_doc_pattern, fixed = TRUE)

ui_doc_hits <- function(files, pattern, comment_only = FALSE) {
  hits <- character()
  for (f in files) {
    x <- readLines(f, warn = FALSE, encoding = "UTF-8")
    if (comment_only) x <- ifelse(grepl("^\\s*#", x), x, "")
    i <- grep(pattern, x, perl = TRUE)
    if (length(i)) hits <- c(hits, paste0(basename(f), ":", i, ": ", trimws(x[i])))
  }
  hits
}

test_that("no help page, README or article carries an internal reference", {
  root <- testthat::test_path("..", "..")
  files <- c(list.files(file.path(root, "man"), "[.]Rd$", full.names = TRUE),
             list.files(file.path(root, "vignettes"), "[.]Rmd$", recursive = TRUE, full.names = TRUE),
             file.path(root, "README.md"))
  files <- files[file.exists(files)]
  skip_if(!length(files), "the source tree (man/, vignettes/) is not here")
  hits <- ui_doc_hits(files, ui_doc_pattern_nodate)
  expect(!length(hits), paste0("internal references in the documents:\n", paste0("  ", hits, collapse = "\n")))
})

test_that("no comment of a series' template or README carries an internal reference", {
  files <- list.files(system.file("series", package = "tflspec"), "[.](yml|md)$",
                      recursive = TRUE, full.names = TRUE)
  expect_gt(length(files), 20L)
  hits <- c(ui_doc_hits(grep("[.]yml$", files, value = TRUE), ui_doc_pattern, comment_only = TRUE),
            ui_doc_hits(grep("[.]md$", files, value = TRUE), ui_doc_pattern))
  expect(!length(hits), paste0("internal references in the series' files:\n", paste0("  ", hits, collapse = "\n")))
})
