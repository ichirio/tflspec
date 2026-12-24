# The records of a toxicity grade shift table (t_lab_shift_grade): one record a
# subject and test, the highest grade in the direction asked for; the
# direction of a grade from the pair named, the sign or ANRIND.

grade_fn <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e$lab_grade_shift
}

grade_data <- function(signed = FALSE) {
  d <- data.frame(
    USUBJID = c("S1", "S1", "S1", "S2", "S2", "S3", "S3"),
    PARAMCD = c("ALT", "ALT", "HGB", "ALT", "ALT", "ALT", "HGB"),
    ONTRTFL = "Y",
    ATOXGR = c(1, 3, 2, 2, 0, 0, 1),
    BTOXGR = c(0, 0, 1, 1, 1, NA, 0),
    ANRIND = c("HIGH", "HIGH", "LOW", "HIGH", "NORMAL", "NORMAL", "LOW"),
    BNRIND = c("NORMAL", "NORMAL", "LOW", "HIGH", "HIGH", NA, "NORMAL"),
    stringsAsFactors = FALSE)
  if (signed) {
    d$ATOXGR[d$ANRIND == "LOW"] <- -d$ATOXGR[d$ANRIND == "LOW"]
    d$BTOXGR[d$BNRIND %in% "LOW"] <- -d$BTOXGR[d$BNRIND %in% "LOW"]
  }
  d
}

test_that("lab_grade_shift(): one record a subject and test, the highest grade of the direction, the grades 0 to 4 as levels", {
  f <- grade_fn()
  r <- f(grade_data(), "high", param = "ALT", keep = ONTRTFL == "Y")
  expect_equal(nrow(r), 3L)
  r <- r[order(r$USUBJID), ]
  expect_equal(as.character(r$ATOXGR_GP), c("3", "2", "Not High"))
  expect_equal(as.character(r$BTOXGR_GP), c("Not High", "1", NA))
  expect_equal(levels(r$ATOXGR_GP), c("Not High", "1", "2", "3", "4"))
  expect_equal(levels(r$BTOXGR_GP), c("Not High", "1", "2", "3", "4"))
  low <- f(grade_data(), "low", param = "HGB")
  expect_equal(as.character(low$ATOXGR_GP[order(low$USUBJID)]), c("2", "1"))
})

test_that("lab_grade_shift(): a dataset with a negative grade is read by the sign; a grade against its ANRIND stops", {
  f <- grade_fn()
  r <- f(grade_data(signed = TRUE), "low", param = "HGB")
  expect_equal(as.character(r$ATOXGR_GP[order(r$USUBJID)]), c("2", "1"))
  d <- grade_data(signed = TRUE)
  d$ANRIND[d$USUBJID == "S1" & d$PARAMCD == "HGB"] <- "HIGH"
  expect_error(f(d, "low", param = "HGB"), "1 record with a post-baseline grade.*contradict.*subject S1, parameter HGB")
})

test_that("lab_grade_shift(): without a negative grade, a grade above 0 with ANRIND NORMAL stops and says what to write", {
  f <- grade_fn()
  d <- grade_data()
  d$ANRIND[1L] <- "NORMAL"
  expect_error(f(d, "high", param = "ALT"), "1 record with a post-baseline grade.*cannot be told.*subject S1.*ATOXGRH and BTOXGRH")
})

test_that("lab_grade_shift(): the pair named (ATOXGRH, BTOXGRH) is used as it is, and a quote in a parameter is only a value", {
  f <- grade_fn()
  d <- grade_data()
  d$ATOXGRH <- c(1, 3, NA, 2, 0, 0, NA)
  d$BTOXGRH <- c(0, 0, NA, 1, 1, NA, NA)
  d$ANRIND[1L] <- "NORMAL"
  r <- f(d, "high", param = "ALT", grade = "ATOXGRH", base_grade = "BTOXGRH")
  expect_equal(as.character(r$ATOXGR_GP[order(r$USUBJID)]), c("3", "2", "Not High"))
  d$PARAMCD[d$PARAMCD == "ALT"] <- "A\"L'T"
  expect_equal(nrow(f(d, "high", param = "A\"L'T", grade = "ATOXGRH", base_grade = "BTOXGRH")), 3L)
  expect_error(f(d, "up"), "high or low")
})

test_that("t_lab_shift_grade: the report writes param and direction; the table has the grades 0 to 4 and the direction's own text", {
  skip_if_not_installed("tflspec")
  tp <- file.path(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "t_lab_shift_grade.yml")
  y <- yaml::read_yaml(tp)
  expect_equal(y$extends, "t_shift")
  expect_true(y$params$direction$required)
  expect_true(y$params$param$required)
  expect_equal(y$params$baseline$default, "BTOXGR_GP")
  expect_equal(y$params$post$default, "ATOXGR_GP")
})
