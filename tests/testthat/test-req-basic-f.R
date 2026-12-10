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

test_that("SR0888 tfl_write_ard_spec() writes an ARD definition to a workbook", {
  skip_if_not_installed("readxl")
  f <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_ard_spec(tfl_ard_spec_template(), f)
  expect_true(all(c("study", "datasets", "populations", "analyses") %in% readxl::excel_sheets(f)))
  expect_s3_class(tfl_read_ard_spec(f, check = FALSE), "tfl_ard_spec")
})

test_that("SR0889 tfl_write_specs() writes several definitions into one workbook", {
  skip_if_not_installed("readxl")
  sp <- tfl_read_report_spec(rbf_ex(c("report.xlsx", "study.xlsx")))
  f <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_specs(f, ard = tfl_ard_spec_template(), table = sp, report = sp,
                  listing = tfl_listing_spec(rbf_listing_rows(), check = FALSE))
  sh <- readxl::excel_sheets(f)
  expect_true(all(c("datasets", "tables", "report", "listings") %in% sh))
  expect_identical(sum(sh == "study"), 1L)
})

test_that("SR0890 tfl_write_table_spec() writes a table definition, which reads back the same", {
  skip_if_not_installed("readxl")
  sp <- tfl_read_table_spec(rbf_ex("DM.xlsx"))
  f <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_table_spec(sp, f)
  expect_true(all(c("tables", "variables", "cells") %in% readxl::excel_sheets(f)))
  expect_equal(unclass(tfl_read_table_spec(f))[-1L], unclass(sp)[-1L])
})

test_that("SR0891 tfl_table_spec_template() gives a table definition scaffold from an ARD", {
  skip_if_not_installed("cards")
  ard <- cards::ard_stack(cards::ADSL, .by = ARM,
                          cards::ard_continuous(variables = AGE,
                                                statistic = ~ cards::continuous_summary_fns(c("N", "mean"))),
                          .total_n = TRUE)
  sp <- tfl_table_spec_template(ard, cols = "ARM", output_id = "DM")
  expect_s3_class(sp, "tfl_table_spec")
  expect_identical(sp$tables$cols, "ARM")
  expect_true("AGE" %in% sp$variables$variable)
})

test_that("SR0892 tfl_as_table_spec() makes a table definition from a plan", {
  sp <- suppressMessages(tfl_as_table_spec(rbf_plan(), output_id = "T1"))
  expect_s3_class(sp, "tfl_table_spec")
  expect_identical(sp$tables$cols, "TRT")
  expect_identical(sp$tables$output_id, "T1")
})

test_that("SR0893 tfl_read_report_spec() reads a report definition workbook", {
  skip_if_not_installed("readxl")
  sp <- tfl_read_report_spec(rbf_ex(c("report.xlsx", "study.xlsx")))
  expect_s3_class(sp, "tfl_table_spec")
  expect_gt(nrow(sp$report), 0L)
  expect_gt(nrow(sp$page), 0L)
})

test_that("SR0894 tfl_read_ard_spec() reads an ARD definition and checks it", {
  skip_if_not_installed("readxl")
  f <- withr::local_tempfile(fileext = ".xlsx")
  a <- tfl_ard_spec_template()
  tfl_write_ard_spec(a, f)
  expect_s3_class(tfl_read_ard_spec(f), "tfl_ard_spec")
  a$analyses[1L, c("output_id", "analysis_id", "method")] <- c("T1", "A", "no such method")
  tfl_write_ard_spec(a, f)
  expect_error(tfl_read_ard_spec(f), "unknown method")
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

test_that("SR0897 tfl_write_report_spec() writes a report definition with its report sheets", {
  skip_if_not_installed("readxl")
  sp <- tfl_read_report_spec(rbf_ex(c("report.xlsx", "study.xlsx")))
  f <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_report_spec(sp, f)
  expect_true(all(c("report", "page", "titles") %in% readxl::excel_sheets(f)))
  expect_identical(tfl_read_report_spec(f)$report, sp$report)
})

test_that("SR0898 tfl_table_spec() makes the table definition from R arguments", {
  sp <- tfl_table_spec(tables = data.frame(output_id = "T1", cols = "TRT01A"))
  expect_s3_class(sp, "tfl_table_spec")
  expect_identical(sp$tables$cols, "TRT01A")
})

test_that("SR0899 tfl_read_listing_spec() reads a listing definition workbook and checks it", {
  skip_if_not_installed("readxl")
  f <- withr::local_tempfile(fileext = ".xlsx")
  sp <- tfl_listing_spec(rbf_listing_rows())
  tfl_write_listing_spec(sp, f)
  back <- tfl_read_listing_spec(f)
  expect_s3_class(back, "tfl_listing_spec")
  expect_identical(back$listing_cols$vars, c("USUBJID", "AEDECOD"))
  bad <- rbf_listing_rows()
  bad$listings$max_rows <- "4.5"
  tfl_write_listing_spec(tfl_listing_spec(bad, check = FALSE), f)
  expect_error(tfl_read_listing_spec(f), "max_rows")
})

test_that("SR0900 tfl_write_listing_spec() writes the listing definition to a workbook", {
  skip_if_not_installed("readxl")
  f <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_listing_spec(tfl_listing_spec(rbf_listing_rows()), f)
  expect_true(all(c("listings", "listing_cols") %in% readxl::excel_sheets(f)))
})

test_that("SR0901 tfl_as_listing_spec() makes a listing definition from a listing written in code", {
  skip_if_not_installed("cards")
  d <- as.data.frame(cards::ADSL)[1:10, c("USUBJID", "AGE", "SEX")]
  d$SEX <- as.character(d$SEX)
  p <- table_plan(d) |>
    plan_listing(listing_col("USUBJID", label = "Subject"), listing_col("AGE", label = "Age"))
  sp <- tfl_as_listing_spec(p, "L-1", dataset = "ADSL")
  expect_s3_class(sp, "tfl_listing_spec")
  expect_identical(sp$listing_cols$vars, c("USUBJID", "AGE"))
  expect_identical(sp$listings$dataset, "ADSL")
})

test_that("SR0902 tfl_listing() makes the listing's pages from the definition and the data", {
  d <- data.frame(USUBJID = c("S-01", "S-02", "S-03"), AEDECOD = c("Rash", "Cough", "Fever"),
                  stringsAsFactors = FALSE)
  sp <- tfl_listing_spec(list(
    listings = data.frame(output_id = "L-1", dataset = "ADAE", sort = "USUBJID"),
    listing_cols = data.frame(output_id = "L-1", vars = c("USUBJID", "AEDECOD"),
                              label = c("Subject", "Term"))))
  pages <- suppressMessages(tfl_listing(d, sp, "L-1"))
  expect_gt(length(pages), 0L)
})

test_that("SR0903 tfl_fig_spec() makes the figure's Excel spec from its parts", {
  x <- tfl_example_fig_spec()
  spec <- tfl_fig_spec(x$plots, x$roles, x$filters, x$levels, x$legend, x$options)
  expect_identical(spec$plots$plot_id, x$plots$plot_id)
  expect_identical(names(spec), names(x))
})

test_that("SR0904 tfl_fig_list_template() makes the figure list's Excel scaffold", {
  path <- withr::local_tempfile(fileext = ".xlsx")
  tfl_fig_list_template(tfl_example_adam(), path)
  expect_true(all(c("plots", "styles", "args") %in% openxlsx::getSheetNames(path)))
})

test_that("SR0905 tfl_read_fig_spec() reads the figure's Excel spec", {
  adam <- tfl_example_adam()
  path <- withr::local_tempfile(fileext = ".xlsx")
  tfl_fig_spec_template(adam, path, spec = tfl_example_fig_spec())
  spec <- tfl_read_fig_spec(path)
  expect_identical(spec$plots$plot_id, tfl_example_fig_spec()$plots$plot_id)
})

test_that("SR0906 tfl_check_fig_spec() checks the figure's Excel spec", {
  adam <- tfl_example_adam()
  expect_identical(nrow(suppressMessages(tfl_check_fig_spec(tfl_example_fig_spec(), adam))), 0L)
  bad <- tfl_example_fig_spec()
  bad$plots$legend_pos[1L] <- "somewhere"
  out <- suppressMessages(tfl_check_fig_spec(bad, adam))
  expect_true(any(grepl("legend_pos", out$message)))
})

test_that("SR0907 tfl_fig_code() makes the code from the figure's Excel spec", {
  code <- tfl_fig_code(tfl_example_fig_spec(), "F-KM-1", adam = tfl_example_adam())
  expect_named(code, "F-KM-1")
  expect_match(code[[1L]], "ggplot", fixed = TRUE)
})

test_that("SR0908 tfl_write_fig_code() writes the code to a file for each figure", {
  dir <- withr::local_tempdir()
  paths <- tfl_write_fig_code(tfl_example_fig_spec(), dir, "F-KM-1", adam = tfl_example_adam())
  expect_true(all(file.exists(paths)))
  expect_identical(readLines(paths[1L]),
                   strsplit(tfl_fig_code(tfl_example_fig_spec(), "F-KM-1", adam = tfl_example_adam())[[1L]],
                            "\n", fixed = TRUE)[[1L]])
})

test_that("SR0909 tfl_fig_list_code() makes the code of every row of the figure list", {
  skip_if_not_installed("patchwork")
  adam <- tfl_example_adam()
  path <- withr::local_tempfile(fileext = ".xlsx")
  tfl_fig_list_template(adam, path)
  code <- tfl_fig_list_code(path, adam)
  expect_named(code, c("F-14.2.1", "F-14.2.2", "F-14.2.3"))
})

test_that("SR0910 tfl_fig_spec_template() writes the figure's Excel spec scaffold", {
  adam <- tfl_example_adam()
  path <- withr::local_tempfile(fileext = ".xlsx")
  tfl_fig_spec_template(adam, path)
  expect_true(all(c("plots", "roles", "filters", "levels", "legend", "options", "adam_vars",
                    "adam_values") %in% openxlsx::getSheetNames(path)))
})
