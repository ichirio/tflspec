# Moved out of tests/testthat/test-order-levels.R (attic).

test_that("a records dataset without TRT01AN gets the arms' order of ADSL", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("haven")
  d <- lv_study(withr::local_tempdir(), c("adsl", "adlb", "adae"))
  arms <- sort(unique(as.character(adsl$TRT01A)))
  want <- rev(arms)
  expect_false(identical(want, arms))
  put <- function(id, name, args) {
    tfl_write_output(tfl_set_report_set(tfl_output(id, "table",
                                template = c(list(name = name), args)), "SAF"),
                     file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  put("T-LA", "lab_abnormal", list())
  st <- tfl_read_study_spec(d)
  code <- paste(tfl_ard_code(st, output_id = "T-LA", save = FALSE, dir = d), collapse = "\n")
  # the records keep their arm; its order is ADSL's
  expect_match(code, "adlb <- haven::read_xpt(\"adam/adlb.xpt\") |>\n  blank_as_na() |>\n  order_levels(", fixed = TRUE)
  expect_match(code, "from = adsl", fixed = TRUE)
  ard <- suppressMessages(suppressWarnings(tfl_build_ard(st, d, output_id = "T-LA", save = FALSE)))
  expect_identical(lv_levels(ard, "ABNORMAL"), want)
})

test_that("RACE follows RACEN, SEX follows SEXN, where ADSL has the pair", {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("haven")
  out <- function(d) {
    tfl_write_output(tfl_set_report_set(tfl_output("T-SU", "table",
                                template = list(name = "summary",
                                                by = "TRT01A", continuous = "AGE",
                                                            categorical = c("SEX", "RACE"))), "SAF"),
                     file.path(d, "spec", "outputs", "T-SU.yml"))
    suppressMessages(suppressWarnings(tfl_build_ard(tfl_read_study_spec(d), d, output_id = "T-SU", save = FALSE)))
  }
  lev <- function(ard, v) {
    unique(unlist(lapply(ard$variable_level[ard$variable == v & ard$stat_name == "n"], as.character)))
  }
  races <- sort(unique(adsl$RACE))
  ard <- out(lv_study(withr::local_tempdir(), "adsl", pairs = TRUE))
  expect_identical(lev(ard, "SEX"), c("M", "F"))
  expect_identical(lev(ard, "RACE"), rev(races))
  # without the pairs: as today, the values in the C locale's byte order
  ard0 <- out(lv_study(withr::local_tempdir(), "adsl"))
  expect_identical(lev(ard0, "SEX"), c("F", "M"))
  expect_identical(lev(ard0, "RACE"), races[order(races, method = "radix")])
})
