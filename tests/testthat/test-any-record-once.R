# The subjects with a record (ANY_RECORD, spec 7-1-8-3 SR1275) made for the
# reports asked for only, each template report resolved once in a check
# (tflspec#1357): a check of k drafts in a study of m reports does work of
# O(k + m), never k x m.  The package's sample data (fictional) only.

aro_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
}

# A study of `m` table reports of the sample data: demog (no ANY_RECORD: its
# analyses read BIGN's subjects) and adverse events (ANY_RECORD), in turn
aro_study <- function(m, env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "ARO-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  tpl <- list(
    c("  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A]",
      "  continuous: [AGE]", "  categorical: [SEX]"),
    c("  name: tflspec_v1/t_event", "  by: [TRT01A]", "  from: ADAE",
      "  events:", "    - {id: ANYAE, label: Any TEAE, where: !r TRTEMFL == \"Y\"}"))
  for (i in seq_len(m)) {
    id <- sprintf("T-%d", i)
    writeLines(c(paste0("id: ", id), "kind: table", "label: Subjects", "template:",
                 tpl[[(i - 1L) %% 2L + 1L]]),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  d
}

test_that("SR1275: ANY_RECORD for one report is the whole study's rows of that report, as before (#1357)", {
  aro_skip()
  d <- aro_study(4L)
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d, skip_bad = TRUE)
  b <- tflspec:::.sheets_of_study(d)
  a <- b$ard$analyses
  q <- function(x) suppressWarnings(suppressMessages(x))
  # (the path before #1357: every report's rows made, then the report's kept)
  all_rows <- q(tflspec:::.any_record_rows(a, outs, st, b$table$tables))
  expect_setequal(all_rows$output_id[all_rows$analysis_id %in% "ANY_RECORD"], c("T-2", "T-4"))
  whole <- q(tflspec:::.ard_spec_of_study(st))$spec$analyses
  expect_identical(sum(whole$analysis_id %in% "ANY_RECORD"), 2L)
  for (id in names(outs)) {
    keep <- function(x) {
      x <- x[is.na(x$output_id) | x$output_id %in% id, , drop = FALSE]
      rownames(x) <- NULL
      x
    }
    one_rows <- q(tflspec:::.any_record_rows(keep(a), outs[id], st, b$table$tables))
    expect_identical(keep(one_rows), keep(all_rows))
    one <- q(tflspec:::.ard_spec_of_study(st, output_id = id))$spec$analyses
    expect_identical(keep(one), keep(whole))
  }
})

# Calls to the slow steps in tfl_check_spec(build = TRUE) of `ids`: each
# call's count, and tfl_resolve_output()'s by report
aro_calls <- function(d, ids) {
  ns <- asNamespace("tflspec")
  n <- list(resolve = 0L, any_record = 0L, read_outputs = 0L, tpl_def = 0L)
  by_id <- character()
  resolve <- ns$tfl_resolve_output
  anyrec <- ns$.any_record_rows
  readout <- ns$tfl_read_outputs
  tpldef <- ns$.tpl_def
  local_mocked_bindings(
    tfl_resolve_output = function(output, ...) {
      n$resolve <<- n$resolve + 1L
      by_id <<- c(by_id, output$id %||% NA_character_)
      resolve(output, ...)
    },
    .any_record_rows = function(...) {
      n$any_record <<- n$any_record + 1L
      anyrec(...)
    },
    tfl_read_outputs = function(...) {
      n$read_outputs <<- n$read_outputs + 1L
      readout(...)
    },
    .tpl_def = function(...) {
      n$tpl_def <<- n$tpl_def + 1L
      tpldef(...)
    })
  p <- suppressWarnings(suppressMessages(tfl_check_spec(d, output_id = ids, build = TRUE)))
  expect_identical(nrow(p[p$level %in% "error", , drop = FALSE]), 0L)
  c(n, list(by_id = table(factor(by_id, sprintf("T-%d", 1:6)))))
}

test_that("guard: a check of k drafts in a study of m reports is O(k + m), not k x m (#1357)", {
  aro_skip()
  skip_if_not_installed("rtfreporter")
  d <- aro_study(6L)
  c2 <- aro_calls(d, c("T-1", "T-2"))
  c4 <- aro_calls(d, c("T-1", "T-2", "T-3", "T-4"))
  # (a report not checked is not resolved, whatever the number of drafts;
  # a checked one as often in either check)
  expect_identical(as.integer(c2$by_id[c("T-3", "T-4", "T-5", "T-6")]), rep(0L, 4L))
  expect_identical(as.integer(c4$by_id[c("T-5", "T-6")]), rep(0L, 2L))
  expect_identical(c4$by_id[c("T-1", "T-2")], c2$by_id[c("T-1", "T-2")])
  expect_identical(c4$by_id[c("T-3", "T-4")], c2$by_id[c("T-1", "T-2")], ignore_attr = TRUE)
  # (each slow step: the same count for each draft more, no more than twice
  # the calls for twice the drafts)
  for (s in c("resolve", "any_record", "read_outputs", "tpl_def")) {
    expect_lte(c4[[s]], 2L * c2[[s]])
  }
})
