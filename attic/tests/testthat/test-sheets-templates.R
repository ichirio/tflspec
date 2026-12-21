# Moved out of tests/testthat/test-sheets-templates.R (attic).

# A report written as a template SPEC goes to the `templates` sheet by its
# template's name and arguments; it is not expanded unless asked

st_study <- function() tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))

st_demog <- function(...) {
  tfl_set_report_set(tfl_output("T-9", "table", label = "Demographics",
             template = list(name = "demog", args = list(
               by = "TRT01A", continuous = c("AGE", "AGEU"), categorical = c("AGEGR1", "SEX"),
               labels = c(AGE = "Age (years)", SEX = "Sex, n (%)"), ...))), "SAF")
}

st_code <- function() {
  tfl_output("T-8", "table", label = "Plain",
             content = list(tfl_item("plan_paginate_rows", list(max_rows = 24L))), template = list(name = "tflspec_v1/page_standard+style_table"))
}

st_xlsx <- function(sh) {
  f <- tempfile(fileext = ".xlsx")
  openxlsx::write.xlsx(list(templates = sh$templates, template_rows = sh$template_rows), f)
  f
}

# The workbook's template sheets read back as the reports' template SPECs
# (as tfl_yaml_from_sheets() reads them: text cells)
st_read_tpl <- function(f) {
  sh <- readxl::excel_sheets(f)
  rd <- function(s) {
    if (!s %in% sh) return(NULL)
    as.data.frame(readxl::read_excel(f, sheet = s, col_types = "text"), stringsAsFactors = FALSE)
  }
  tflspec:::.tpl_sheets_decode(rd("templates"), rd("template_rows"), rd("conditions"))
}


test_that("a template report is a row of the templates sheet, read back as the same template and args", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  s <- st_study()
  o <- st_demog()
  sh <- suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = o, `T-8` = st_code())))
  expect_identical(sh$templates$output_id, "T-9")
  expect_identical(sh$templates$template, "demog")
  expect_identical(sh$templates$population, "SAF")
  # nothing of it expanded: no ARD analyses, no content rows
  expect_false("T-9" %in% sh$ard$analyses$output_id)
  expect_false("T-9" %in% sh$table$tables$output_id)
  # the report list and row are there as for any report
  expect_true(all(c("T-9", "T-8") %in% sh$planner$output_id))
  # (only the sample's style sets, its code lists and its ADaM metadata, which
  # no sheet holds, are said)
  said <- c("styles", "codelists", "adam_meta")
  expect_equal(nrow(sh$not_converted[!sh$not_converted$part %in% said, , drop = FALSE]), 0L)
  f <- st_xlsx(sh)
  back <- st_read_tpl(f)
  expect_identical(names(back), "T-9")
  expect_identical(back[["T-9"]]$template$name, "demog")
  expect_identical(back[["T-9"]]$label, "Demographics")
  # (the sheet's population column is demog's set parameter, A2-T: the
  # report's set is written there, never `common:`)
  expect_null(back[["T-9"]]$common)
  a <- back[["T-9"]]$template$args
  expect_identical(a$population, "SAF")
  a$population <- NULL
  b <- o$template$args
  b$population <- NULL
  expect_identical(a[sort(names(a))], b[sort(names(b))])
  # the code report is as ever: its rows, its ARD
  expect_true("T-8" %in% sh$planner$output_id)
})

test_that("the code report is the same with and without a template report beside it", {
  s <- st_study()
  one <- suppressMessages(tfl_sheets_from_spec(s, list(`T-8` = st_code())))
  two <- suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = st_demog(), `T-8` = st_code())))
  for (nm in c("tables", "report")) {
    x <- two$table[[nm]]
    y <- one$table[[nm]]
    x <- x[x$output_id %in% "T-8", ]
    y <- y[y$output_id %in% "T-8", ]
    rownames(x) <- rownames(y) <- NULL
    expect_identical(x, y)
  }
  expect_equal(nrow(one$templates), 0L)
})

test_that("the sheets back to YAML: the template report keeps its template", {
  s <- st_study()
  sh <- suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = st_demog(), `T-8` = st_code())))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  b <- tfl_read_outputs(to)
  expect_identical(b[["T-9"]]$template$name, "demog")
  expect_identical(b[["T-9"]]$template$args$continuous, c("AGE", "AGEU"))
  # (the code report: its style, by its template cell, plan 23 P10)
  expect_identical(b[["T-8"]]$template, list(name = "tflspec_v1/page_standard+style_table"))
})

test_that("an explicit tfl_template_to_spec() first: the sheets write code rows", {
  s <- st_study()
  o <- tfl_template_to_spec(st_demog(), s)
  # (it names its style, a definition of the study's series, and no arguments)
  expect_true(tflspec:::.tpl_is_style_name(o$template$name, s$dir))
  expect_null(o$template$args)
  sh <- suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = o)))
  expect_equal(nrow(sh$templates), 0L)
  expect_true("T-9" %in% sh$ard$analyses$output_id)
  expect_true("T-9" %in% sh$table$tables$output_id)
})

test_that("templates = \"expand\" is the old behaviour: the items on the table and ARD sheets", {
  s <- st_study()
  sh <- suppressMessages(tfl_sheets_from_spec(s, list(`T-9` = st_demog()), templates = "expand"))
  expect_equal(nrow(sh$templates), 0L)
  expect_true("T-9" %in% sh$ard$analyses$output_id)
})

test_that("a list of maps is a template_rows row of YAML; one no YAML holds is named in a warning and a note", {
  s <- st_study()
  o <- st_demog(extra = list(list(a = 1, b = 2)))
  expect_no_warning(sh <- tfl_sheets_from_spec(s, list(`T-9` = o)))
  expect_identical(sh$template_maps$param, "extra")
  expect_identical(sh$template_rows$value[sh$template_rows$param == "extra"], "- a: 1.0\n  b: 2.0")
  o <- st_demog(extra = new.env())
  expect_warning(sh <- tfl_sheets_from_spec(s, list(`T-9` = o)), "extra", class = "tflspec_sheets_not_kept")
  expect_true(any(sh$not_converted$part == "template" & grepl("extra", sh$not_converted$reason)))
  expect_identical(sh$templates$template, "demog")
})

test_that("10-2-6: a template report's own content is a template_rows row of YAML, named on template_maps", {
  s <- st_study()
  o <- st_demog()
  o$content <- list(tfl_item("plan_paginate_rows", list(max_rows = 24L)))
  expect_no_warning(sh <- tfl_sheets_from_spec(s, list(`T-9` = o)))
  expect_identical(sh$template_maps$param, ".content")
  expect_identical(sh$template_rows$value[sh$template_rows$param == ".content"],
                   "- plan_paginate_rows:\n    max_rows: 24")
  expect_false(any(grepl("content", sh$not_converted$reason)))
})
