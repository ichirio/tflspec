# A crossover study small enough to count by hand: each subject takes Drug A
# and then Drug B, S4 drug A only.  ADPER has a row for each treatment of a
# subject; every other dataset says the treatment of its records (TRTA).
#
#                        A                      B              any, each once
#   subjects             S1 S2 S3 S4 (4)        S1 S2 S3 (3)   4
#   an event             S1 S2 (2)              S2 S3 (2)      3
#   a serious one        S1 (1)                 (0)            1
#   severity (AESEV)     S1 mild+severe, S2 mod S2 mild, S3 severe
#   Headache             S1 twice (1)           S2 (1)         2
#   Nausea               S2 (1)                 S3 (1)         2
#   ALT Normal to High   S1 S2 (2)              S2 S3 (2)      3
#   ALT Normal to Normal S3 (1)                 S1 (1)         2
#   ALT High to High     S4 (1)                 (0)            1
#   ALT, mean            20 30 30 50 (32.5)     10 50 60 (40)
#   responders           S1 S2 (2)              S2 (1)
#   women                S1 S3 (2)              S1 S3 (2)      2
#   events in time       S1 S3 (2)              S1 (1)
xo_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  a <- "Drug A"
  b <- "Drug B"
  sl <- data.frame(STUDYID = "XO", USUBJID = paste0("S", 1:4), SUBJID = paste0("S", 1:4), SAFFL = "Y",
                   TRT01A = a, TRT01P = a, AGE = c(30, 40, 50, 60), SEX = c("F", "M", "F", "M"))
  per <- data.frame(USUBJID = c(sl$USUBJID, "S1", "S2", "S3"), TRTA = rep(c(a, b), c(4, 3)))
  per <- cbind(STUDYID = "XO", per, SAFFL = "Y",
               sl[match(per$USUBJID, sl$USUBJID), c("AGE", "SEX")])
  ae <- data.frame(STUDYID = "XO", USUBJID = c("S1", "S1", "S2", "S2", "S3"), TRTA = c(a, a, a, b, b), AESEQ = 1:5,
                   TRTEMFL = "Y", AEBODSYS = "BODY", AEDECOD = c("Headache", "Headache", "Nausea", "Headache", "Nausea"),
                   AESER = c("Y", "N", "N", "N", "N"), AESEV = c("MILD", "SEVERE", "MODERATE", "MILD", "SEVERE"))
  rec <- per[c("STUDYID", "USUBJID", "TRTA")]
  lb <- cbind(rec, PARAMCD = "ALT", PARAM = "ALT (U/L)", AVISIT = "Week 1", AVISITN = 1, ATPT = "1 h",
              BASE = c(10, 20, 30, 40, 10, 20, 30), AVAL = c(20, 30, 30, 50, 10, 50, 60),
              BNRIND = c("NORMAL", "NORMAL", "NORMAL", "HIGH", "NORMAL", "NORMAL", "NORMAL"),
              ANRIND = c("HIGH", "HIGH", "NORMAL", "HIGH", "NORMAL", "HIGH", "HIGH"),
              BTOXGR = c("0", "0", "0", "1", "0", "0", "0"), ATOXGR = c("1", "1", "0", "1", "0", "1", "1"),
              ANL01FL = "Y", ONTRTFL = "Y", ABLFL = "")
  lb$CHG <- lb$AVAL - lb$BASE
  rs <- cbind(rec, PARAMCD = "BOR", PARAM = "Best Overall Response", AVALC = c("CR", "PR", "SD", "PD", "SD", "PR", "SD"))
  tte <- cbind(rec, PARAMCD = "OS", PARAM = "Overall Survival", AVAL = c(5, 6, 7, 8, 4, 9, 9), AVALU = "MONTHS",
               CNSR = c(0, 1, 0, 1, 0, 1, 1))
  x <- list(adsl = sl, adper = per, adae = ae, adlb = lb, adpc = lb, adrs = rs, adtte = tte)
  for (n in names(x)) haven::write_xpt(x[[n]], file.path(d, "adam", paste0(n, ".xpt")))
  .test_study_init(d, adam = "adam", study_id = "XO-1")
  copy_series_templates(d, paste0("tflspec_v1/", tools::file_path_sans_ext(list.files(
    tfl_series_dir_v1(), "[.]yml$"))))
  d
}

# The series templates of a table that take `by` and `subject_from`, by the
# templates themselves: a new one is in the list by itself
xo_templates <- function() {
  f <- list.files(tfl_series_dir_v1(), "^t_.*[.]yml$", full.names = TRUE)
  n <- tools::file_path_sans_ext(basename(f))
  n[vapply(n, function(t) all(c("by", "subject_from") %in% tfl_arg_defs(template = paste0("tflspec_v1/", t))$name), NA)]
}

tfl_series_dir_v1 <- function() {
  system.file("series", "tflspec_v1", "templates", package = "tflspec", mustWork = TRUE)
}
