# A study of the package's sample BDS data (fictional) for the series
# templates tflspec_by_visit and tflspec_trend (their tests share it).

bds_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# The sample ADVS: three visits of two parameters
bds_visits <- c("BASELINE", "CYCLE 2 DAY 1", "CYCLE 3 DAY 1")

bds_advs <- function() {
  vs <- tflspec::advs
  vs[vs$PARAMCD %in% c("SYSBP", "WEIGHT") & vs$AVISIT %in% bds_visits, ]
}

# A study of the sample data (ADSL and ADVS) with tflspec_v1 copied: both
# arms, or one (Drug X's subjects only)
bds_study <- function(d, one_arm = FALSE) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- tflspec::adsl
  vs <- bds_advs()
  if (one_arm) {
    sl <- sl[sl$TRT01A %in% "Drug X", ]
    vs <- vs[vs$USUBJID %in% sl$USUBJID, ]
  }
  for (x in list(list("adsl", sl), list("advs", vs))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "BDS-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# A report written to the study as the code SPEC tfl_template_to_spec()
# makes of it; its ARD (its own rows) and, when asked, its RTF
bds_run <- function(d, id, lines, rtf = TRUE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(lines, f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))
  ard <- as.data.frame(ard)
  if (!is.null(ard$output_id)) ard <- ard[ard$output_id %in% id, , drop = FALSE]
  list(ard = ard, rtf = if (rtf) tfl_run_output(id, dir = d))
}

# The study helpers (ard_stats()), as a figure's program has them
bds_helpers <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

# The statistics counted with dplyr from the sample data: a parameter's
# variable (the records with a value) by arm and visit, the safety set's
# subjects
bds_direct <- function(param, var, one_arm = FALSE) {
  sl <- tflspec::adsl
  sl <- sl[sl$SAFFL %in% "Y" & !is.na(sl$TRT01A), c("USUBJID", "TRT01A")]
  if (one_arm) sl <- sl[sl$TRT01A %in% "Drug X", ]
  sl$TRT01A <- as.character(sl$TRT01A)
  vs <- bds_advs()
  vs <- vs[vs$PARAMCD == param & !is.na(vs[[var]]), c("USUBJID", "AVISIT", var)]
  x <- dplyr::inner_join(vs, sl, by = "USUBJID")
  x$v <- x[[var]]
  x <- dplyr::summarise(dplyr::group_by(x, TRT01A, AVISIT = as.character(AVISIT)),
                        N = dplyr::n(), mean = mean(v),
                        mean_lcl = mean(v) - stats::qt(0.975, dplyr::n() - 1) * stats::sd(v) / sqrt(dplyr::n()),
                        .groups = "drop")
  as.data.frame(x)
}
