# tfl_read_ars_json(): an ARS JSON read back as the model tfl_ars() makes

test_that("an ARS that does not hold together is refused", {
  f <- withr::local_tempfile(fileext = ".json")
  j <- jsonlite::fromJSON(test_path("fixtures", "ars-csd-demographics.json"),
                          simplifyVector = FALSE)
  j$analyses[[1L]]$methodId <- "nope"
  writeLines(jsonlite::toJSON(j, auto_unbox = TRUE), f)
  expect_error(tfl_read_ars_json(f), "nope")
  expect_error(tfl_read_ars_json(tempfile(fileext = ".json")), "existing")
})
