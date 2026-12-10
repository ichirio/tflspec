test_that("the population flags table gives each flag its set id", {
  f <- tfl_population_flags()
  expect_identical(f$set_id[match(c("SAFFL", "FASFL", "ITTFL", "PPROTFL", "PPSFL", "MITTFL",
                                    "ENRLFL", "RANDFL", "COMPLFL", "EFFFL", "PKFL"), f$flag)],
                   c("SAF", "FAS", "ITT", "PPS", "PPS", "MITT", "ENRL", "RAND", "COMPL", "EFF", "PK"))
  expect_true("safety population" %in% f$toc_words[[match("SAFFL", f$flag)]])
  expect_identical(f$flag[order(f$order)][1:3], c("SAFFL", "ITTFL", "FASFL"))
})

test_that("the subject key is the study's keys: id, USUBJID by default", {
  expect_identical(.subject_key(list(study = data.frame(key = "id", value = "SUBJID"))), "SUBJID")
  expect_identical(.subject_key(), "USUBJID")
  expect_identical(.subject_data(), "ADSL")
})
