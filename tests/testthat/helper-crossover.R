# A crossover study small enough to count by hand (made-up data).  Five subjects:
# S1 to S4 take Drug A and then Drug B, S5 drug A only.  ADPER has a row for each
# treatment of a subject; every other dataset says the treatment of its records (TRTA).
# N: Drug A 5, Drug B 4, the Total 5 (each subject once).
#
# The adverse events, record by record (AESEV; * serious):
#              Drug A                                 Drug B
#   S1         Headache mild, Headache severe*        Headache moderate, Vomiting mild
#   S2         Nausea moderate                        Headache mild
#   S3         -                                      Nausea severe, Nausea mild
#   S4         -                                      -
#   S5         Nausea mild*                           (not dosed)
#
# The subjects of a row, so counted once in each column and once in the Total:
#                              Drug A        Drug B        Total
#   any event                  S1 S2 S5  3   S1 S2 S3  3   S1 S2 S3 S5  4
#   a serious one              S1 S5     2   -         0   S1 S5        2
#   NERVOUS, Headache          S1        1   S1 S2     2   S1 S2        2
#   GASTRO                     S2 S5     2   S1 S3     2   S1 S2 S3 S5  4
#     Nausea                   S2 S5     2   S3        1   S2 S3 S5     3
#     Vomiting                 -         0   S1        1   S1           1
#   events (records)           4             5             9
#
# ALT at Week 1 (BASE -> AVAL, High above 45), and S1's Week 2 under Drug A (50, grade 1):
#              Drug A             Drug B
#   S1         20 -> 30  N N      20 -> 20  N N
#   S2         20 -> 50  N H      30 -> 60  N H
#   S3         30 -> 30  N N      30 -> 50  N H
#   S4         50 -> 50  H H      50 -> 80  H H (grade 2)
#   S5         30 -> 60  N H (2)  -
#
# Age and sex: S1 30 F, S2 40 M, S3 50 F, S4 60 M, S5 70 F.
# End of each treatment: S5 stopped Drug A (adverse event), S3 stopped Drug B (withdrawal);
# all others completed both.
# Survival, months (+ censored): Drug A 5 6+ 7 8+ 9 (S1 to S5), Drug B 6 5+ 3 9+ (S1 to S4).
# Concentration at 1 h: Drug A 10 20 30 40 50, Drug B 5 15 25 35.
xo_study <- function(d, reverse = FALSE) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  a <- "Drug A"
  b <- "Drug B"
  id <- paste0("S", 1:5)
  sl <- data.frame(STUDYID = "XO", USUBJID = id, SUBJID = id, SAFFL = "Y", TRT01A = a, TRT01P = a,
                   AGE = c(30, 40, 50, 60, 70), SEX = c("F", "M", "F", "M", "F"),
                   AGEGR1 = c("<50", "<50", ">=50", ">=50", ">=50"))
  who <- c(id, id[1:4])
  per <- data.frame(USUBJID = who, TRTA = rep(c(a, b), c(5, 4)))
  per <- cbind(STUDYID = "XO", per, SAFFL = "Y", sl[match(who, id), c("AGE", "SEX", "AGEGR1")],
               EOTSTT = "COMPLETED", DCTREAS = "")
  per$EOTSTT[c(5, 8)] <- "DISCONTINUED"
  per$DCTREAS[c(5, 8)] <- c("ADVERSE EVENT", "WITHDRAWAL BY SUBJECT")
  ae <- function(id, trt, term, sev, ser = "N") data.frame(USUBJID = id, TRTA = trt, AEDECOD = term, AESEV = sev, AESER = ser)
  ae <- rbind(ae("S1", a, "Headache", "MILD"), ae("S1", a, "Headache", "SEVERE", "Y"), ae("S1", b, "Headache", "MODERATE"),
              ae("S1", b, "Vomiting", "MILD"), ae("S2", a, "Nausea", "MODERATE"), ae("S2", b, "Headache", "MILD"),
              ae("S3", b, "Nausea", "SEVERE"), ae("S3", b, "Nausea", "MILD"), ae("S5", a, "Nausea", "MILD", "Y"))
  ae <- cbind(STUDYID = "XO", ae, AESEQ = seq_len(nrow(ae)), TRTEMFL = "Y",
              AEBODSYS = ifelse(ae$AEDECOD == "Headache", "NERVOUS", "GASTRO"))
  # (related: records 1 3 6 9; leading to discontinuation: records 2 and 7; fatal: record 7)
  ae$AEREL <- c("Y", "N", "Y", "N", "N", "Y", "N", "N", "Y")
  ae$AEACN <- ifelse(seq_len(nrow(ae)) %in% c(2, 7), "DRUG WITHDRAWN", "DOSE NOT CHANGED")
  ae$AESDTH <- ifelse(seq_len(nrow(ae)) == 7, "Y", "N")
  rec <- per[c("STUDYID", "USUBJID", "TRTA")]
  hi <- function(x) ifelse(x > 45, "HIGH", "NORMAL")
  lb <- cbind(rec, AVISIT = "Week 1", AVISITN = 1, BASE = c(20, 20, 30, 50, 30, 20, 30, 30, 50),
              AVAL = c(30, 50, 30, 50, 60, 20, 60, 50, 80), ATOXGR = c("0", "1", "0", "1", "2", "0", "1", "1", "2"))
  lb <- rbind(lb, transform(lb[1L, ], AVISIT = "Week 2", AVISITN = 2, AVAL = 50, ATOXGR = "1"))
  lb <- cbind(lb, PARAMCD = "ALT", PARAM = "ALT (U/L)", BNRIND = hi(lb$BASE), ANRIND = hi(lb$AVAL),
              BTOXGR = ifelse(lb$BASE > 45, "1", "0"), CHG = lb$AVAL - lb$BASE, ANL01FL = "Y", ONTRTFL = "Y", ABLFL = "")
  pc <- cbind(rec, PARAMCD = "DRUG", PARAM = "Drug (ng/mL)", ATPT = "1 h", ATPTN = 1, AVISIT = "Day 1",
              AVAL = c(10, 20, 30, 40, 50, 5, 15, 25, 35))
  rs <- cbind(rec, PARAMCD = "BOR", PARAM = "Best Overall Response", AVALC = c("CR", "PR", "SD", "PD", "SD", "SD", "PR", "SD", "SD"))
  tte <- cbind(rec, PARAMCD = "OS", PARAM = "Overall Survival", AVAL = c(5, 6, 7, 8, 9, 6, 5, 3, 9), AVALU = "MONTHS",
               CNSR = c(0, 1, 0, 1, 0, 0, 1, 0, 1))
  vs <- transform(lb, PARAMCD = "DIABP", PARAM = "Diastolic Blood Pressure (mmHg)")
  x <- list(adsl = sl, adper = per, adae = ae, adlb = lb, advs = vs, adpc = pc, adrs = rs, adtte = tte)
  # (`reverse`: the same records in the other order; no number may depend on it)
  if (reverse) x <- lapply(x, function(z) z[rev(seq_len(nrow(z))), , drop = FALSE])
  for (n in names(x)) haven::write_xpt(x[[n]], file.path(d, "adam", paste0(n, ".xpt")))
  .test_study_init(d, adam = "adam", study_id = "XO-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# Every template of the series that makes a report (not the page and style ones)
xo_templates <- function() {
  f <- list.files(tfl_series_dir_v1(), "[.]yml$")
  setdiff(tools::file_path_sans_ext(f), grep("^(page|style)_", tools::file_path_sans_ext(f), value = TRUE))
}

tfl_series_dir_v1 <- function() {
  system.file("series", "tflspec_v1", "templates", package = "tflspec", mustWork = TRUE)
}

# A study's subjects under an ID nothing else can hold, in every dataset
id_named <- function(d) {
  for (f in list.files(file.path(d, "adam"), "[.]xpt$", full.names = TRUE)) {
    x <- haven::read_xpt(f)
    for (v in intersect(c("USUBJID", "SUBJID"), names(x))) x[[v]] <- paste0("NOBODY-", x[[v]])
    haven::write_xpt(x, f)
  }
  d
}
# Does an object hold such an ID: all of it, its attributes and its functions with what they carry
id_in <- function(x) length(grepRaw("NOBODY-", serialize(x, NULL), fixed = TRUE)) > 0L

# The report's ARD, made and saved: no ID in it, nor in any file it was saved in, read again
expect_ard_no_id <- function(d, lines, info) {
  expect_true(id_in(structure(1, a = "NOBODY-S1")))
  writeLines(c("id: XO", lines), file.path(d, "spec", "outputs", "XO.yml"))
  a <- suppressMessages(suppressWarnings(tfl_build_ard(tfl_read_study_spec(d), dir = d, output_id = "XO", save = TRUE)))
  expect_false(id_in(a), info = info)
  files <- setdiff(list.files(d, recursive = TRUE, full.names = TRUE), list.files(file.path(d, "adam"), full.names = TRUE))
  saved <- grep("[.]rds$", files, value = TRUE, ignore.case = TRUE)
  expect_gt(length(saved), 0L)
  for (f in files) expect_length(grepRaw("NOBODY-", readBin(f, "raw", file.size(f)), fixed = TRUE), 0L)
  for (f in saved) expect_false(id_in(readRDS(f)), info = paste(info, basename(f)))
  as.data.frame(a)
}
