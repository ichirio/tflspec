# `denominator` on the summary family (summary, demog, disposition), ae_overview and
# orr (D2b): the percentages' base as NULL, a number, numbers named by the values of
# `by`, an analysis data's id, or "data" (the records' subjects).  The column
# headings' N is not moved, except for header_n = "denominator" on ae_overview.

d2_pops <- list(list(id = "SAF", label = "Safety Analysis Set"),
                list(id = "ITT", label = "Intent-To-Treat Analysis Set"))
d2_codelists <- list(TRT01A = c("Drug X", "Control"), TRT01P = c("Drug X", "Control"))

d2_expand <- function(name, args = list(), ...) {
  base <- switch(name,
    summary = list(population = "SAF", by = "TRT01A", categorical = "SEX"),
    demog = list(population = "SAF", by = "TRT01A", categorical = "SEX"),
    disposition = list(population = "SAF", by = "TRT01A", categorical = "EOSSTT"),
    ae_overview = list(population = "SAF", by = "TRT01A"),
    orr = list(population = "ITT"))
  tfl_template_expand(name, c(base, args, list(...)), codelists = d2_codelists, population = d2_pops)
}
d2_an <- function(x, id) Filter(function(a) identical(a$id, id), x$ard$analyses)[[1L]]
d2_ids <- function(x) vapply(x$ard$analysis_data, function(d) d$id, "")
d2_all_msg <- function(tpl, by = "TRT01A") {
  sprintf(paste0("%s: denominator takes NULL (the analysis set), \"data\" (the records' subjects), ",
                 "a number, numbers named by the values of %s, or an analysis data's id."), tpl, by)
}

# ---- a report: the unknown data id ----

d2_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  # 12 subjects of DMY-001: 6 an arm; the safety set leaves out 6 and 12
  id <- sprintf("DMY-001-%03d", 1:12)
  sl0 <- tflspec::adsl
  sl <- rbind(sl0[sl0$TRT01A == "Drug X", ][1:6, ], sl0[sl0$TRT01A == "Control", ][1:6, ])
  sl$USUBJID <- id
  sl$TRT01A <- sl$TRT01P <- rep(c("Drug X", "Control"), each = 6)
  sl$SAFFL <- ifelse(seq_len(12) %in% c(6, 12), "N", "Y")
  sl$ITTFL <- "Y"
  sl$SEX <- ifelse(seq_len(12) %in% c(1, 2, 4, 7, 9, 10, 11), "F", "M")
  # the status at the end of the study: subjects 3 and 8 have none
  sl$EOSSTT <- c("COMPLETED", "COMPLETED", NA, "DISCONTINUED", "COMPLETED", "COMPLETED",
                 "DISCONTINUED", NA, "COMPLETED", "COMPLETED", "DISCONTINUED", "COMPLETED")
  # treatment-emergent events (subjects 6 and 12 are outside the safety set):
  # 1 headache (mild), nausea (moderate, serious); 2 headache (mild, then severe);
  # 3 nausea (mild); 6 headache; 7 headache (moderate, serious); 8 nausea (severe),
  # vomiting (mild); 12 nausea
  ae <- data.frame(
    n = c(1, 1, 2, 2, 3, 6, 7, 8, 8, 12),
    pt = c("Headache", "Nausea", "Headache", "Headache", "Nausea", "Headache", "Headache",
           "Nausea", "Vomiting", "Nausea"),
    sev = c("MILD", "MODERATE", "MILD", "SEVERE", "MILD", "MILD", "MODERATE", "SEVERE", "MILD",
            "MILD"),
    ser = c("N", "Y", "N", "N", "N", "N", "Y", "N", "N", "N"),
    stringsAsFactors = FALSE)
  a0 <- tflspec::adae[1L, ]
  a0 <- a0[rep(1L, nrow(ae)), ]
  a0$USUBJID <- id[ae$n]
  a0$TRT01A <- sl$TRT01A[ae$n]
  a0$AEDECOD <- ae$pt
  a0$AESEV <- ae$sev
  a0$AESER <- ae$ser
  a0$TRTEMFL <- "Y"
  a0$SAFFL <- sl$SAFFL[ae$n]
  a0 <- a0[setdiff(names(a0), "TRT01AN")]
  # the best overall response (ITT set; subjects 5, 6 and 12 have no record)
  bor <- data.frame(n = c(1:4, 7:11),
                    resp = c("CR", "PR", "SD", "PD", "PR", "CR", "PD", "PR", "PD"),
                    stringsAsFactors = FALSE)
  r0 <- tflspec::adrs[tflspec::adrs$PARAMCD == "BOR", ][1L, ]
  r0 <- r0[rep(1L, nrow(bor)), ]
  r0$USUBJID <- id[bor$n]
  r0$TRT01A <- r0$TRT01P <- sl$TRT01A[bor$n]
  r0$ITTFL <- "Y"
  r0$SAFFL <- sl$SAFFL[bor$n]
  r0$AVALC <- bor$resp
  r0 <- r0[setdiff(names(r0), c("TRT01AN", "TRT01PN"))]
  for (x in list(list("adsl", sl), list("adae", a0), list("adrs", r0))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "DMY-001")
  copy_series_templates(d, series = "tflspec_v1")
  list(dir = d, adsl = sl, adae = a0, adrs = r0)
}
d2_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("rtfreporter")
}

# a report of a template: its ARD (as a data frame), the header's text and the program
d2_report <- function(s, name, args, own = NULL) {
  f <- file.path(s$dir, "spec", "outputs", "T-DV.yml")
  pop <- args$population %||% "SAF"
  args$population <- NULL
  # (`by` is required, no default; disposition's status variable too)
  if (name %in% c("summary", "disposition", "ae_overview") && is.null(args$by)) args$by <- "TRT01A"
  if (name == "disposition" && is.null(args$categorical)) args$categorical <- "EOSSTT"
  tfl_write_output(tfl_set_report_set(tfl_output("T-DV", "table",
                              template = c(list(name = name), c(
                                # (demog, summary and disposition take the analysis set from the
                                # report's `population:`)
                                if (!name %in% c("demog", "stf_t02_demog", "summary", "disposition")) {
                                  list(population = pop)
                                }, args)),
                              ard = own), pop), f)
  st <- tfl_read_study_spec(s$dir)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-DV", dir = s$dir, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  p <- suppressMessages(tfl_content_run(ro, ard))
  pg <- suppressMessages(rtfreporter::plan_apply(p, "pages"))
  hdr <- vapply(unlist(pg[[1L]]$col_header, recursive = FALSE), function(z) {
    paste(as.character(unlist(z)), collapse = "")
  }, "")
  list(ard = as.data.frame(ard), header = gsub("\n", " ", hdr, fixed = TRUE),
       code = paste(suppressMessages(tfl_ard_code(st, output_id = "T-DV")), collapse = "\n"))
}

# the n, N and p the ARD gives a level of a variable in an arm (NA: not a statistic of it)
d2_cells <- function(ard, var, level, arm, analysis = NULL) {
  chr1 <- function(z) vapply(z, function(v) paste(as.character(unlist(v)), collapse = "|"), "")
  k <- ard$variable == var & chr1(ard$variable_level) == level & chr1(ard$group1_level) == arm
  if (!is.null(analysis)) k <- k & ard$analysis_id == analysis
  a <- ard[k, ]
  vapply(c(n = "n", N = "N", p = "p"), function(s) {
    i <- match(s, a$stat_name)
    if (is.na(i)) NA_real_ else as.numeric(unlist(a$stat[[i]]))
  }, 0)
}

# ---- the numbers, by hand, from the data ----

d2_by_hand <- function(s) {
  sl <- s$adsl
  saf <- sl[sl$SAFFL == "Y", ]
  arms <- c("Drug X", "Control")
  ev <- s$adae[s$adae$USUBJID %in% saf$USUBJID, ]
  list(arms = arms, saf = saf, ev = ev,
       set = vapply(arms, function(a) sum(saf$TRT01A == a), 0L),
       itt = vapply(arms, function(a) sum(sl$TRT01A == a), 0L),
       tested = vapply(arms, function(a) length(unique(ev$USUBJID[ev$TRT01A == a])), 0L),
       # women of the safety set, a report's own analysis data (adsl_female)
       fem = vapply(arms, function(a) sum(saf$TRT01A == a & saf$SEX == "F"), 0L))
}
d2_own <- list(analysis_data = list(list(
  id = "adsl_female", from = "ADSL", population = "SAF",
  where = tfl_r("SEX == \"F\""))))

test_that("hand counts of the fixture: the checks below rest on them", {
  d2_skip()
  s <- d2_study(withr::local_tempdir())
  h <- d2_by_hand(s)
  expect_identical(unname(h$set), c(5L, 5L))
  expect_identical(unname(h$itt), c(6L, 6L))
  expect_identical(unname(h$tested), c(3L, 2L))
  expect_identical(unname(h$fem), c(3L, 4L))
  # the status at the end of the study: a value for 4 of the 5 in each arm of the safety set
  expect_identical(unname(vapply(h$arms, function(a) sum(!is.na(h$saf$EOSSTT[h$saf$TRT01A == a])), 0L)),
                   c(4L, 4L))
  # the events kept, a record each: 5 and 3
  expect_identical(unname(vapply(h$arms, function(a) sum(h$ev$TRT01A == a), 0L)), c(5L, 3L))
})

# the denominators of each form: the N of an arm
d2_forms <- function(h, records = FALSE) {
  c(list(
    set = list(den = NULL, N = h$set),
    one = list(den = 20, N = c("Drug X" = 20L, Control = 20L)),
    vec = list(den = c("Drug X" = 7, Control = 8), N = c("Drug X" = 7L, Control = 8L)),
    itt = list(den = "adsl_itt", N = h$itt),
    own = list(den = "adsl_female", N = h$fem)),
    if (records) list(data = list(den = "data", N = h$tested)))
}
