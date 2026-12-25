# Helpers of the t_survival tests: a fictional study (the package's adsl and
# adtte), reports of the template built in process as a study's programs
# build them, the numbers survival's own functions give for the same records.

ts_study <- function(env = parent.frame()) {
  as_study(withr::local_tempdir(.local_envir = env))
}

ts_report <- function(d, id, lines = character(), name = "t_survival", kind = "table", more = character()) {
  writeLines(c(paste0("id: ", id), paste0("kind: ", kind), paste0("label: ", id), "template:",
               paste0("  name: tflspec_v1/", name), paste0("  ", lines), more),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

# each report's ARD (a data frame) and, for a table, its RTF lines
# (warnings = TRUE: each report's `warnings` holds the messages of the ARD build's warnings, not hidden)
ts_build <- function(d, ids, warnings = FALSE) {
  out <- file.path(d, "rtf")
  dir.create(out, showWarnings = FALSE)
  before <- ls(globalenv(), all.names = TRUE)
  withr::defer(rm(list = setdiff(ls(globalenv(), all.names = TRUE), before), envir = globalenv()))
  tflspec:::.study_setup_eval(globalenv())
  for (f in list.files(file.path(d, "spec", "series", "tflspec_v1", "R"), "[.]R$", full.names = TRUE)) {
    sys.source(f, globalenv())
  }
  withr::local_dir(d)
  st <- tfl_read_study_spec(".")
  res <- list()
  for (id in ids) {
    o <- tfl_resolve_output(tfl_read_output(file.path("spec", "outputs", paste0(id, ".yml"))), st)
    seen <- character()
    a <- suppressMessages(withCallingHandlers(
      tfl_build_ard(st, dir = ".", output_id = id, save = FALSE),
      warning = function(w) { seen <<- c(seen, conditionMessage(w)); invokeRestart("muffleWarning") }))
    a <- as.data.frame(a[a$output_id %in% id, , drop = FALSE])
    rtf <- NULL
    p <- NULL
    if (identical(o$kind, "table")) {
      p <- suppressWarnings(suppressMessages(tfl_content_run(o, a, study = st)))
      doc <- tfl_report(o, content = p, study = st)
      f <- file.path(out, paste0(id, ".rtf"))
      suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = TRUE))
      rtf <- paste(readLines(f, warn = FALSE), collapse = "\n")
    }
    res[[id]] <- list(ard = a, rtf = rtf, plan = p, warnings = if (warnings) seen else character())
  }
  res
}

# a statistic of an ARD as a number: the analysis, the group (group1_level),
# the statistic's name, and the variable level when the analysis has several
# (f_km's comparison rows hold the group in `variable_level`: `by_level`)
ts_stat <- function(ard, analysis, group, name, level = NULL, by_level = FALSE) {
  lv <- function(x) vapply(x, function(z) if (length(z)) as.character(z[[1L]]) else "", "")
  k <- ard$analysis_id %in% analysis & ard$stat_name %in% name
  k <- k & if (by_level) lv(ard$variable_level) %in% group else lv(ard$group1_level) %in% group
  if (!is.null(level)) k <- k & lv(ard$variable_level) %in% level
  as.numeric(unlist(ard$stat[k]))
}

# the records of the PFS (or another endpoint) of the intention-to-treat set
ts_records <- function(param = "PFS") {
  s <- tflspec::adsl[tflspec::adsl$ITTFL %in% "Y", c("USUBJID", "TRT01P")]
  d <- merge(tflspec::adtte[tflspec::adtte$PARAMCD == param, setdiff(names(tflspec::adtte), "TRT01P")],
             s, by = "USUBJID")
  d$ev <- as.integer(d$CNSR == 0)
  d$TRT01P <- factor(d$TRT01P, levels = c("Control", "Drug X"))
  d
}

# four records a group, the times 1 to 4, all of them events (a median of 2.5
# in each group, no censored subject): the study's ADaM files written anew
ts_events_only <- function(d) {
  adsl <- tflspec::adsl
  adtte <- tflspec::adtte
  adsl$TRT01P <- as.character(adsl$TRT01P)
  adtte$TRT01P <- as.character(adtte$TRT01P)
  pick <- c(sort(adsl$USUBJID[adsl$TRT01P == "Control" & adsl$ITTFL == "Y"])[1:4],
            sort(adsl$USUBJID[adsl$TRT01P == "Drug X" & adsl$ITTFL == "Y"])[1:4])
  adsl <- adsl[adsl$USUBJID %in% pick, ]
  adtte <- adtte[adtte$USUBJID %in% pick, ]
  k <- adtte$PARAMCD == "PFS"
  adtte$AVAL[k] <- stats::ave(seq_len(sum(k)), adtte$TRT01P[k], FUN = seq_along)
  adtte$CNSR[k] <- 0L
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adtte), file.path(d, "adam", "adtte.xpt"))
  invisible(d)
}

# hand-made times: Control 1 (event), 1 (censored), 3, 5 (event), 5 (censored);
# Drug X 2 (censored), 3, 4, 6 (events): the ADaM files written anew, the times in days
ts_range_records <- function(d) {
  adsl <- tflspec::adsl
  adtte <- tflspec::adtte
  adsl$TRT01P <- as.character(adsl$TRT01P)
  adtte$TRT01P <- as.character(adtte$TRT01P)
  id <- function(g, n) sort(adsl$USUBJID[adsl$TRT01P == g & adsl$ITTFL == "Y"])[seq_len(n)]
  pick <- c(id("Control", 5), id("Drug X", 4))
  adsl <- adsl[adsl$USUBJID %in% pick, ]
  adtte <- adtte[adtte$USUBJID %in% pick & adtte$PARAMCD == "PFS", ]
  adtte <- adtte[match(pick, adtte$USUBJID), ]
  adtte$AVAL <- c(1, 1, 3, 5, 5, 2, 3, 4, 6)
  adtte$CNSR <- c(0L, 1L, 0L, 0L, 1L, 1L, 0L, 0L, 0L)
  adtte$AVALU <- "DAYS"
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adtte), file.path(d, "adam", "adtte.xpt"))
  invisible(d)
}

# a Control group whose median and quartiles are not reached but have a lower limit
# (14 subjects, an event at 1, 2 and 3, the rest censored: the median NE with a lower
# limit of 3, the first quartile NE with 1, the third NE with none), and a Drug X group
# with an event each (4 subjects): the ADaM files written anew, the times in days
ts_ne_records <- function(d) {
  adsl <- tflspec::adsl
  adtte <- tflspec::adtte
  adsl$TRT01P <- as.character(adsl$TRT01P)
  adtte$TRT01P <- as.character(adtte$TRT01P)
  id <- function(g, n) sort(adsl$USUBJID[adsl$TRT01P == g & adsl$ITTFL == "Y"])[seq_len(n)]
  pick <- c(id("Control", 14), id("Drug X", 4))
  adsl <- adsl[adsl$USUBJID %in% pick, ]
  adtte <- adtte[adtte$USUBJID %in% pick & adtte$PARAMCD == "PFS", ]
  adtte <- adtte[match(pick, adtte$USUBJID), ]
  adtte$AVAL <- c(1:14, 1:4)
  adtte$CNSR <- c(0L, 0L, 0L, rep(1L, 11), rep(0L, 4))
  adtte$AVALU <- "DAYS"
  haven::write_xpt(tflspec:::.ai_chr(adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adtte), file.path(d, "adam", "adtte.xpt"))
  invisible(d)
}

# many small groups: `n_groups` groups G001, G002, ... of 2 to 25 subjects each, random times and events (a
# seed), the ADaM files written anew, the times in days
ts_many_groups <- function(d, n_groups = 120L, seed = 11L) {
  set.seed(seed)
  adsl <- tflspec::adsl[tflspec::adsl$ITTFL %in% "Y", ][1L, ]
  adtte <- tflspec::adtte[tflspec::adtte$USUBJID %in% adsl$USUBJID & tflspec::adtte$PARAMCD == "PFS", ][1L, ]
  size <- sample(2:25, n_groups, replace = TRUE)
  g <- rep(sprintf("G%03d", seq_len(n_groups)), size)
  n <- length(g)
  sl <- adsl[rep(1L, n), ]
  sl$USUBJID <- sprintf("S%05d", seq_len(n))
  sl$TRT01P <- g
  tt <- adtte[rep(1L, n), ]
  tt$USUBJID <- sl$USUBJID
  tt$TRT01P <- g
  tt$AVAL <- sample(1:30, n, replace = TRUE)
  prob <- rep(stats::runif(n_groups, 0.1, 1), size)
  tt$CNSR <- as.integer(stats::runif(n) > prob)
  tt$CNSR[!stats::ave(tt$CNSR == 0, g, FUN = any)] <- 0L
  tt$AVALU <- "DAYS"
  haven::write_xpt(tflspec:::.ai_chr(sl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(tt), file.path(d, "adam", "adtte.xpt"))
  invisible(d)
}
