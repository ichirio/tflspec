# An item that repeats over condition rows (`params:` and `conditions:`, as
# f_forest_hr's HR and t_event's EVT) is reviewed row by row, with each
# {param} filled from the row (.items_by_row()).

# the review of the study of every template's report (ep_study()), with the
# forest's conditions rows `rows` (YAML lines) in place of the sample's
.ir_review <- function(rows = NULL) {
  d <- ep_study(withr_tempdir())
  if (!is.null(rows)) {
    f <- file.path(d, "spec", "outputs", "X-f_forest_hr.yml")
    txt <- readLines(f)
    at <- grep("^  conditions:", txt)
    txt <- c(txt[seq_len(at)], paste0("    - ", rows), txt[-seq_len(at + 1L)])
    writeLines(txt, f)
  }
  sh <- tfl_sheets_from_yaml(d, templates = "expand")
  facts <- tfl_data_facts(list(ADSL = adsl, ADTTE = adtte, ADAE = adae, ADLB = adlb),
                          populations = sh$ard)
  tfl_review_spec(ard = sh$ard, facts = facts)
}

test_that("a forest plot with subgroup rows has no A02 for its {where}", {
  skip_if_not_installed("haven")
  r <- .ir_review(c("{subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}",
                    "{subgroup: SEX, subgroup_lvl: M, where: !r SEX == \"M\"}"))
  expect_false(any(r$rule %in% c("A02", "A03") & r$output_id %in% "X-f_forest_hr"))
  expect_false(any(grepl("{where}", r$message, fixed = TRUE)))
})

test_that("a wrong column in one condition row is one A02 naming the real condition and the row", {
  skip_if_not_installed("haven")
  r <- .ir_review(c("{subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}",
                    "{subgroup: SEX, subgroup_lvl: M, where: !r SEXX == \"M\"}"))
  a <- r[r$rule == "A02" & r$output_id %in% "X-f_forest_hr", ]
  expect_identical(nrow(a), 1L)
  expect_match(a$message, 'SEXX == "M"', fixed = TRUE)
  expect_match(a$message, "no column SEXX", fixed = TRUE)
  expect_match(a$message, "conditions row 3: subgroup SEX, subgroup_lvl M", fixed = TRUE)
  expect_false(any(r$rule == "A03" & r$output_id %in% "X-f_forest_hr"))
})

test_that("a condition no record meets is one A03 naming the row", {
  skip_if_not_installed("haven")
  r <- .ir_review(c("{subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}",
                    "{subgroup: SEX, subgroup_lvl: Z, where: !r SEX == \"Z\"}"))
  a <- r[r$rule == "A03" & r$output_id %in% "X-f_forest_hr", ]
  expect_identical(nrow(a), 1L)
  expect_match(a$message, 'SEX == "Z"', fixed = TRUE)
  expect_match(a$message, "conditions row 3: subgroup SEX, subgroup_lvl Z", fixed = TRUE)
  expect_false(any(r$rule == "A02" & r$output_id %in% "X-f_forest_hr"))
})

test_that("t_event's rows are reviewed with their own where, and an item without params is as before", {
  skip_if_not_installed("haven")
  r <- .ir_review()
  expect_false(any(r$rule %in% c("A02", "A03") & r$output_id %in% c("X-t_event", "X-t_summary")))
  # the facts hold the filled conditions
  d <- ep_study(withr_tempdir())
  sh <- tfl_sheets_from_yaml(d, templates = "expand")
  facts <- tfl_data_facts(list(ADSL = adsl, ADTTE = adtte, ADAE = adae), populations = sh$ard)
  expect_true(any(grepl('SEX == "F"', facts$conditions$where, fixed = TRUE)))
  expect_true(any(grepl('AESER == "Y"', facts$conditions$where, fixed = TRUE)))
  expect_false(any(grepl("{", facts$conditions$where, fixed = TRUE)))
})

test_that(".items_by_row() fills every field the rules read and leaves an item without params alone", {
  a <- data.frame(output_id = "T-1", analysis_id = c("X", "Y"),
                  params = c("sg | lvl", NA), by = c("{sg}", "ARM"),
                  where = c('{sg} == "{lvl}"', "AGE > 1"), stringsAsFactors = FALSE)
  cs <- data.frame(output_id = "T-1", analysis_id = "X", row = c("1", "2"),
                   sg = c("SEX", "RACE"), lvl = c("F", NA), stringsAsFactors = FALSE)
  x <- list(analyses = a, conditions = cs)
  b <- .items_by_row(x)
  expect_identical(b$analysis_id, c("X", "X", "Y"))
  expect_identical(b$by, c("SEX", "RACE", "ARM"))
  expect_identical(b$where, c('SEX == "F"', 'RACE == ""', "AGE > 1"))
  expect_identical(b$cond_row[3L], NA_character_)
  expect_match(b$cond_row[2L], "conditions row 2: sg RACE", fixed = TRUE)
})

# Every template's report, reviewed: no message shows a {param} left unfilled.
# A brace a message shows on purpose is listed here with its reason.
test_that("no review message of any shipped template's report has an unfilled {...}", {
  skip_if_not_installed("haven")
  r <- .ir_review()
  open <- r[grepl("[{][A-Za-z_.]+[}]", r$message), ]
  allowed <- list()  # (none: a cell format such as "{mean} ({sd})" is no template's default)
  for (k in seq_len(nrow(open))) {
    ok <- any(vapply(allowed, function(p) grepl(p, open$message[k], fixed = TRUE), NA))
    expect_true(ok, info = paste(open$output_id[k], open$rule[k], open$message[k]))
  }
  # (every shipped template that makes a report is in the study: the
  # style and page templates are no reports)
  shipped <- sub("[.]yml$", "", list.files(system.file("series", "tflspec_v1", "templates",
                                                      package = "tflspec")))
  expect_setequal(setdiff(shipped, names(ep_reports)), c("page_small", "page_standard",
                                                         "style_figure", "style_table"))
})
