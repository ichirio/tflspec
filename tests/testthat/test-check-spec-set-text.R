# The header's text of the analysis set against the set the data carry
# (4-2-3-2, R/check_spec_set_text.R)

st_study <- list(data = list(populations = list(list(id = "SAF", label = "Safety Analysis Set"),
                                                list(id = "FAS", label = "Full Analysis Set"),
                                                list(id = "PPS"))))
st_out <- function(set, text = NULL, more = NULL) {
  o <- list(id = "T-1", kind = "table",
            data = c(list(c(list(id = "adsl_x", from = "ADSL"), if (!is.null(set)) list(population = set))), more))
  if (!is.null(text)) o$tokens <- list(OUTPUT_POPULATION = text)
  o
}
st_rows <- function(...) .check_set_text_rows(st_out(...), "T-1", st_study)

test_that("4-2-3-2: a written text that is not the label of the data's set is noted, with both texts", {
  r <- st_rows("FAS", "Safety Analysis Set")
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "note")
  expect_identical(r$part, "page")
  expect_identical(r$item, "tokens$OUTPUT_POPULATION")
  expect_match(r$message, "\"Safety Analysis Set\"", fixed = TRUE)
  expect_match(r$message, "\"Full Analysis Set\"", fixed = TRUE)
  # a set with no label prints its id
  expect_match(st_rows("PPS", "Per Protocol")$message, "\"PPS\"", fixed = TRUE)
  # an emptied text over data of a set
  expect_match(st_rows("SAF", "")$message, "prints \"\"", fixed = TRUE)
})

test_that("4-2-3-2: a written text over data of no set is noted", {
  r <- st_rows(NULL, "Safety Analysis Set")
  expect_identical(r$level, "note")
  expect_match(r$message, "\"Safety Analysis Set\"", fixed = TRUE)
  expect_match(r$message, "have no analysis set", fixed = TRUE)
})

test_that("4-2-3-2: no note for the label itself, for no written text, and for data of several sets", {
  expect_identical(nrow(st_rows("SAF", "Safety Analysis Set")), 0L)
  expect_identical(nrow(st_rows("SAF")), 0L)
  expect_identical(nrow(st_rows(NULL)), 0L)
  two <- list(list(id = "adsl_den", from = "ADSL", population = "FAS"))
  expect_identical(nrow(st_rows("SAF", "Safety, of the full set", two)), 0L)
})
