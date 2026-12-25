# An `!r` of a template or a report comes out as R in the official program
# (tflspec 6-2-7), in every place of an argument: a value, a map, a list, a map
# in a list, and the entries of a named vector, which were once written as a
# quoted text (`c(EOTSTT.text = "...")`).

rp_code <- function(fn, args) paste(tfl_item_code(tfl_item(fn, args)), collapse = " ")

test_that("an !r is written as R, whatever place of an argument it stands in (6-2-7)", {
  r <- tfl_r("paste0('a', 'b')")
  expect_identical(rp_code("plan_total", list(label = r)), "plan_total(label = paste0('a', 'b'))")
  expect_identical(rp_code("plan_labels", list(variable = list(SEX = r))), "plan_labels(variable = c(SEX = paste0('a', 'b')))")
  expect_identical(rp_code("plan_labels", list(SEX = list(F = r, M = "Male"))),
                   "plan_labels(SEX = c(F = paste0('a', 'b'), M = \"Male\"))")
  expect_identical(rp_code("plan_nest", list(DCTREAS = list(EOTSTT = r))), "plan_nest(DCTREAS = c(EOTSTT = paste0('a', 'b')))")
  expect_identical(rp_code("plan_levels", list(SEX = list(r, "M"))), "plan_levels(SEX = list(paste0('a', 'b'), \"M\"))")
  one <- rp_code("plan_col_header", list(lines = list(list(line = "1", cols = "row_label", text = r))))
  expect_match(one, "text = paste0('a', 'b')", fixed = TRUE)
  # (never a name with `.text`, never the R as a quoted text)
  for (code in c(rp_code("plan_nest", list(DCTREAS = list(EOTSTT = r))), one)) {
    expect_false(grepl(".text", code, fixed = TRUE))
    expect_false(grepl("\"paste0", code, fixed = TRUE))
  }
})

test_that("SR1460: t_disposition's program holds the nest as code, not as a quoted text", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-4"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  writeLines(c("id: S-1", "kind: table", "label: Disposition", "template:", "  name: tflspec_v1/t_disposition",
               "  population: SAF", "  where: !r AGE > 40"), file.path(d, "spec", "outputs", "S-1.yml"))
  st <- tfl_read_study_spec(d)
  o <- suppressWarnings(tfl_template_resolve(tfl_read_output(file.path(d, "spec", "outputs", "S-1.yml")), study = d))
  code <- paste(suppressWarnings(tfl_content_code(o, study = st)), collapse = "\n")
  expect_false(grepl(".text", code, fixed = TRUE))
  expect_false(grepl("\"local(", code, fixed = TRUE))
  expect_match(code, "plan_nest(", fixed = TRUE)
  expect_match(code, "DCTREAS = c\\(\\s*EOTSTT = local\\(")
  expect_silent(parse(text = code))
  # the ARD program: a data row's where and then, an analysis argument, each R, none a quoted text
  ard <- paste(suppressWarnings(tfl_ard_code(st, output_id = "S-1", save = FALSE)), collapse = "\n")
  expect_match(ard, "filter(AGE > 40)", fixed = TRUE)
  expect_match(ard, "status_levels()", fixed = TRUE)
  expect_match(ard, "only = level_rows(EOTSTT, \"DISCONTINUED\")", fixed = TRUE)
  expect_false(grepl("\"AGE > 40\"|\"status_levels|\"level_rows", ard))
})
