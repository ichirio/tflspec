# Basic normal-path tests of chapter 10 requirements, 10-3 (the definition
# workbooks; functional spec, tfl_dev spec/tflspec/10-excel.md), named by
# their IDs.  One check of each requirement only; the edges and errors come
# after the spec settles.  Fictional data only.

rbf_ex <- function(f) system.file("extdata", "ard-spec", f, package = "tflspec")

# a plan over the fictional cards::ADSL: the age and the sex by arm
rbf_plan <- function() {
  skip_if_not_installed("cards")
  adsl <- cards::ADSL
  adsl$SEX <- as.character(adsl$SEX)
  adsl$TRT <- as.character(adsl$ARM)
  ard <- cards::ard_stack(
    adsl, .by = TRT,
    cards::ard_continuous(
      variables = AGE,
      statistic = ~ cards::continuous_summary_fns(c("N", "mean", "sd"))),
    cards::ard_categorical(variables = SEX, statistic = ~ c("n", "p")),
    .total_n = TRUE)
  table_plan(suppressMessages(normalize_ard(ard)), cols = "TRT", rows = c(group = "variable")) |>
    plan_cells(continuous = c("n" = "{N:d}", "Mean (SD)" = "{mean} ({sd})"),
               categorical = "{n:d} ({p:.1f%})")
}

rbf_listing_rows <- function() {
  list(
    listings = data.frame(output_id = "L-1", type = NA, dataset = "ADAE", where = NA,
                          sort = "USUBJID", max_rows = NA, stringsAsFactors = FALSE),
    listing_cols = data.frame(output_id = c("L-1", "L-1"), vars = c("USUBJID", "AEDECOD"),
                              label = c("Subject", "Term"), stringsAsFactors = FALSE))
}

test_that("SR0887 tfl_read_table_spec() reads a table definition workbook", {
  skip_if_not_installed("readxl")
  sp <- tfl_read_table_spec(rbf_ex("DM.xlsx"))
  expect_s3_class(sp, "tfl_table_spec")
  expect_gt(nrow(sp$tables), 0L)
  expect_gt(nrow(sp$variables), 0L)
})

test_that("SR0893 tfl_read_table_spec() reads a report definition workbook", {
  skip_if_not_installed("readxl")
  sp <- tfl_read_table_spec(rbf_ex(c("report.xlsx", "study.xlsx")))
  expect_s3_class(sp, "tfl_table_spec")
  expect_gt(nrow(sp$report), 0L)
  expect_gt(nrow(sp$page), 0L)
})

test_that("SR0895 tfl_ard_spec() makes an ARD definition from a list of data frames", {
  a <- tfl_ard_spec_template()
  sheets <- unclass(a)
  sheets <- sheets[intersect(names(sheets), names(tflspec:::.ard_spec_sheets))]
  b <- tfl_ard_spec(sheets)
  expect_s3_class(b, "tfl_ard_spec")
  expect_identical(names(b), names(a))
})

test_that("SR0896 tfl_ard_spec_template() gives an empty ARD definition scaffold", {
  a <- tfl_ard_spec_template()
  expect_true(is.list(a))
  expect_true(all(c("study", "datasets", "populations", "analyses") %in% names(a)))
  expect_identical(nrow(a$analyses), 0L)
})

test_that("SR0898 tfl_table_spec() makes the table definition from R arguments", {
  sp <- tfl_table_spec(tables = data.frame(output_id = "T1", cols = "TRT01A"))
  expect_s3_class(sp, "tfl_table_spec")
  expect_identical(sp$tables$cols, "TRT01A")
})

