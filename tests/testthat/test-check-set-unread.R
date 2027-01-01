# SR1554: a data row that carries the report's set is a carrier only if something of
# the report reads it (tfl_check_spec(), .check_set_rows()).  Fictional data only.

su_st <- list(data = list(populations = list(list(id = "SAF"), list(id = "ITT"))))
su_row <- function(id, from, pop = NULL, ...) Filter(Negate(is.null), list(id = id, from = from, population = pop, ...))
su_report <- function(rows, analyses, ...) {
  spec_output("table", "T-U", label = "A table", content = list(tfl_item("table_plan", list(cols = "TRT01A"))),
              ard = list(analysis_data = rows, analyses = analyses), ...)
}
su_an <- function(data) list(id = "BIGN", method = "categorical", data = data, variables = list("TRT01A"))
su_unread <- function(p) p[grepl("are not kept to it", p$message, fixed = TRUE), , drop = FALSE]

test_that("SR1554 the set is carried by a data nothing reads: a warning naming the read data and the unread one", {
  o <- su_report(list(su_row("adsl_saf", "ADSL"), su_row("adsl_saf_1", "ADSL", "SAF")), list(su_an("adsl_saf")))
  p <- .check_set_rows(o, "T-U", su_st)
  w <- su_unread(p)
  expect_identical(nrow(w), 1L)
  expect_identical(w$level, "warning")
  expect_match(w$message, "the page names analysis set SAF", fixed = TRUE)
  expect_false(grepl("report T-U", w$message, fixed = TRUE))
  expect_match(w$message, "every subject of the dataset", fixed = TRUE)
  expect_match(w$message, "the analyses read (adsl_saf) are not kept to it", fixed = TRUE)
  expect_match(w$message, "Write `population: SAF` on adsl_saf, or change the analyses' `data:` to adsl_saf_1.", fixed = TRUE)
  expect_identical(w$rule, "K41")
  # (the sentence an app translates: its template and its values)
  expect_identical(.check_run$fields[[.check_field_key(w)]]$template, .check_sentences[["K41_all"]])
})

test_that("SR1554 a data read through another data (from, subjects_in, join) is read", {
  o <- su_report(list(su_row("adsl_saf", "ADSL", "SAF"), su_row("ae_all", "ADAE", subjects_in = "adsl_saf")),
                 list(su_an("ae_all")))
  expect_identical(nrow(su_unread(.check_set_rows(o, "T-U", su_st))), 0L)
  o <- su_report(list(su_row("adsl_saf", "ADSL", "SAF"), su_row("sub1", "adsl_saf")), list(su_an("sub1")))
  expect_identical(nrow(su_unread(.check_set_rows(o, "T-U", su_st))), 0L)
})

test_that("SR1554 quiet: a read data carries the set; a second set beside it; no analyses; a template report", {
  # (the set read, and another data of another set beside)
  o <- su_report(list(su_row("adsl_saf", "ADSL", "SAF"), su_row("adsl_itt", "ADSL", "ITT")),
                 list(su_an("adsl_saf"), list(id = "X", method = "categorical", data = "adsl_itt", variables = list("TRT01A"))))
  expect_identical(nrow(su_unread(.check_set_rows(o, "T-U", su_st))), 0L)
  # (a half written report: no analyses yet)
  o <- su_report(list(su_row("adsl_saf", "ADSL"), su_row("adsl_saf_1", "ADSL", "SAF")), list())
  expect_identical(nrow(su_unread(.check_set_rows(o, "T-U", su_st))), 0L)
  # (a report that is a template's)
  o <- su_report(list(su_row("adsl_saf", "ADSL"), su_row("adsl_saf_1", "ADSL", "SAF")), list(su_an("adsl_saf")),
                 template = list(name = "tflspec_v1/t_summary"))
  expect_identical(nrow(su_unread(.check_set_rows(o, "T-U", su_st))), 0L)
})

test_that("SR1554 quiet: the data is read only from R text (content `!r`, rework, plan_layers)", {
  rows <- list(su_row("adsl_saf", "ADSL"), su_row("adsl_saf_1", "ADSL", "SAF"))
  o <- su_report(rows, list(su_an("adsl_saf")))
  # (an analysis of no data of the rows, the content reads adsl_saf_1 in R)
  o$ard$analyses <- list()
  o$content <- list(tfl_item("table_plan", list(cols = "TRT01A", rework = tfl_r("adsl_saf_1 |> head()"))))
  expect_identical(nrow(su_unread(.check_set_rows(o, "T-U", su_st))), 0L)
  o$content <- list(list(plan_layers = list(data = tfl_r("study$adam$ADSL[adsl_saf_1$USUBJID, ]"))))
  expect_identical(nrow(su_unread(.check_set_rows(o, "T-U", su_st))), 0L)
})

test_that("SR1554 the numbers of a read data with another set are said as that set's; the data to change is the one of the unread one's dataset", {
  # (the data read has ENRL, the page says SAF)
  o <- su_report(list(su_row("adsl_enrl", "ADSL", "ENRL"), su_row("adsl_saf_1", "ADSL")), list(su_an("adsl_enrl")),
                 data = list(population = "SAF"))
  # (the page's set, the data map's, is SAF; adsl_saf_1 takes it and nothing reads it)
  w <- su_unread(.check_set_rows(o, "T-U", su_st))
  expect_identical(nrow(w), 1L)
  expect_match(w$message, "the numbers are of the set ENRL.", fixed = TRUE)
  expect_false(grepl("every subject", w$message, fixed = TRUE))
  # (several read: adae first, with its subjects from the ADSL data; the one to change is the ADSL data with no set)
  o <- su_report(list(su_row("ae_all", "ADAE", subjects_in = "adsl_saf"), su_row("adsl_saf", "ADSL"),
                      su_row("adsl_saf_1", "ADSL", "SAF")),
                 list(su_an("ae_all"), su_an("adsl_saf")))
  w <- su_unread(.check_set_rows(o, "T-U", su_st))
  expect_identical(nrow(w), 1L)
  expect_match(w$message, "Write `population: SAF` on adsl_saf, or change", fixed = TRUE)
  # (two read of the dataset, none with a set: no one named)
  o <- su_report(list(su_row("a1", "ADSL"), su_row("a2", "ADSL"), su_row("adsl_saf_1", "ADSL", "SAF")),
                 list(su_an("a1"), su_an("a2")))
  w <- su_unread(.check_set_rows(o, "T-U", su_st))
  expect_match(w$message, "on a1, a2, or change the analyses' `data:` to adsl_saf_1", fixed = TRUE)
})
