# tfl_check_spec() without the notes about variables with no code list
# (R/check_spec_no_codelist.R), for a test that counts or compares rows and
# uses data with no lists of its own
check_spec_no_cl <- function(...) {
  ck <- tfl_check_spec(...)
  ck[!grepl("^No code list for |: the study has no code list of ", ck$message), , drop = FALSE]
}
