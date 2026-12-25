# SR0373: a variable a report uses with no code list of the study: a note for
# the report when its order is undecided (a text with no number variable), and
# one note for the study naming every such variable

ncl_report <- c("id: T-1", "kind: table", "label: Vital signs by visit",
                "template:", "  name: tflspec_v1/t_by_visit", "  population: SAF", "  from: ADVS",
                "  param: [SYSBP]", "  by: [TRT01A]")

ncl_study <- function(d, drop_pair = FALSE, lists = character()) {
  bds_study(d)
  if (drop_pair) {
    for (x in c("adsl", "advs")) {
      df <- haven::read_xpt(file.path(d, "adam", paste0(x, ".xpt")))
      df$TRT01AN <- NULL
      haven::write_xpt(df, file.path(d, "adam", paste0(x, ".xpt")))
    }
  }
  if (length(lists)) writeLines(c("codelists:", paste0("  ", lists)), file.path(d, "spec", "defaults.yml"))
  writeLines(ncl_report, file.path(d, "spec", "outputs", "T-1.yml"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  ck[ck$level == "note" & ck$part %in% c("codelists", "study") & grepl("code list", ck$message), , drop = FALSE]
}

test_that("SR0373 a text variable with a number variable: one study note, no report note", {
  skip_if_not_installed("haven")
  n <- ncl_study(withr::local_tempdir())
  expect_identical(n$part, "study")
  expect_true(is.na(n$output_id))
  expect_match(n$item, "TRT01A", fixed = TRUE)
  expect_match(n$message, "a value nobody has does not appear", fixed = TRUE)
})

test_that("SR0373 a text variable with no number variable: a report note too, once for the report", {
  skip_if_not_installed("haven")
  n <- ncl_study(withr::local_tempdir(), drop_pair = TRUE)
  expect_identical(sort(n$part), c("codelists", "study"))
  r <- n[n$part == "codelists", ]
  expect_identical(r$output_id, "T-1")
  expect_identical(r$item, "TRT01A")
  expect_match(r$message, "order of its values is not set by a code list", fixed = TRUE)
})

test_that("a variable with a code list of the study gets no note", {
  skip_if_not_installed("haven")
  n <- ncl_study(withr::local_tempdir(), drop_pair = TRUE,
                 lists = "TRT01A: [Drug X, Placebo, Combination]")
  expect_identical(nrow(n), 0L)
})
