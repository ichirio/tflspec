# Rows of chapter 3 that no test named (t_listing_summary): one basic check
# each.  Fictional data: 12 subjects of the sample ADSL and a small ADPP.

rl_adpp <- function() {
  sl <- tflspec::adsl
  sl <- sl[sl$SAFFL %in% "Y", ][seq_len(12L), ]
  base <- c(CMAX = 12.3, AUCLST = 981.2, TMAX = 1.5)
  k <- seq_len(nrow(sl))
  do.call(rbind, lapply(names(base), function(p) data.frame(
    STUDYID = sl$STUDYID, USUBJID = sl$USUBJID, PARCAT1 = "DRUGX", PARAMCD = p,
    AVAL = round(base[[p]] * (1 + ((k * 7L) %% 11L - 5L) / 20), 4L), stringsAsFactors = FALSE)))
}

rl_run <- function(d, lines, id = "LS-1") {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: PK parameters by subject", "template:",
               "  name: tflspec_v1/t_listing_summary", "  population: SAF", "  from: ADPP",
               "  by: [TRT01A]", "  param_var: PARCAT1", "  across: PARAMCD", lines), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
  list(ard = as.data.frame(ard), rtf = tfl_run_output(id, dir = d))
}

rl_study <- function(env = parent.frame()) {
  skip_on_cran()
  for (p in c("haven", "cards", "rtfreporter")) skip_if_not_installed(p)
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  for (x in list(list("adsl", tflspec::adsl), list("adpp", rl_adpp()))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "RL-1")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

rl_chr <- function(v) {
  vapply(v, function(x) if (is.null(x) || !length(x) || is.na(x[[1L]])) "" else as.character(x[[1L]]), "")
}

test_that("SR1110 t_listing_summary: a column no record has makes no ARD row; its summary cells are empty", {
  d <- rl_study()
  r <- rl_run(d, c("codelists:", "  PARAMCD: [{value: TMAX}, {value: CMAX}, {value: AUCLST}, {value: CLAST}]"))
  expect_false("CLAST" %in% rl_chr(r$ard$group3_level))
  expect_true(all(c("TMAX", "CMAX", "AUCLST") %in% rl_chr(r$ard$group3_level)))
  # (the column itself is still there)
  expect_true(any(grepl("CLAST", readLines(r$rtf, warn = FALSE), fixed = TRUE)))
})

test_that("SR1121 t_listing_summary: a flat formats key is the variable's format, with PARAMCD among the groups", {
  d <- rl_study()
  r <- rl_run(d, "  formats: {\"AVAL:mean\": 1}")
  a <- r$ard[r$ard$stat_name == "mean", ]
  expect_gt(nrow(a), 0L)
  expect_identical(unlist(a$stat_fmt), vapply(a$stat, cards::label_round(1L), ""))
})
