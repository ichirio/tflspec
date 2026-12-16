# A listing YAML -> sheets -> YAML: the items and a column's arguments the
# sheets' columns cannot say go as YAML in content_more / more, and come
# back -- nothing lost (#447)

lsm_study <- function(content, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("datasets:", "  - dataset: ADAE", "    path: data/adae.rds"),
             file.path(d, "spec", "data.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_output("L-1", "listing", label = "Adverse events",
                  data = list(source = "dataset", data = "adae_sub"),
                  ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE"))),
                  content = content, template = list(name = "tflspec_v1/standard_letter"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "L-1.yml"))
  d
}

lsm_key <- function(items) {
  vapply(items, function(it) paste(it$fn, paste(deparse(it$args[order(names(it$args))]), collapse = "")), "")
}

test_that("the items the sheets cannot say: in content_more, and back", {
  content <- list(
    tfl_item("plan_listing", list(
      cols = list(tfl_call("listing_col", list(vars = list("USUBJID"), label = "Subject", width = 12L)),
                  tfl_call("listing_col", list(vars = list("AEDECOD"), label = "Term", width = 30L,
                                               rel_width = 2L))),
      type = "listing")),
    tfl_item("plan_hide", list(cols = list("AESEQ"))),
    tfl_item("plan_paginate_rows", list(max_rows = 20L, page_by = "USUBJID")),
    tfl_item("plan_blanks", list(where = "records")))
  d <- lsm_study(content)
  sh <- tfl_sheets_from_yaml(d)
  ls <- sh$listing$listings
  expect_match(ls$content_more[ls$output_id %in% "L-1"], "plan_hide", fixed = TRUE)
  expect_match(ls$content_more[ls$output_id %in% "L-1"], "page_by", fixed = TRUE)
  lc <- sh$listing$listing_cols
  expect_match(lc$more[lc$output_id %in% "L-1"][2L], "rel_width", fixed = TRUE)
  expect_true(is.na(lc$more[lc$output_id %in% "L-1"][1L]))
  # (said by the columns: the blank row, the type)
  expect_identical(ls$blank_row[ls$output_id %in% "L-1"], "TRUE")
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  back <- tfl_read_outputs(to)[["L-1"]]
  expect_setequal(lsm_key(back$content), lsm_key(tfl_read_outputs(d)[["L-1"]]$content))
})

test_that("a listing the columns say whole: no content_more, as before", {
  content <- list(
    tfl_item("plan_listing", list(cols = list(
      tfl_call("listing_col", list(vars = list("USUBJID"), label = "Subject", width = 12L))))),
    tfl_item("plan_paginate_rows", list(max_rows = 20L)))
  d <- lsm_study(content)
  sh <- tfl_sheets_from_yaml(d)
  ls <- sh$listing$listings
  expect_true(is.null(ls$content_more) || all(is.na(ls$content_more)))
  expect_identical(ls$max_rows[ls$output_id %in% "L-1"], "20")
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  back <- tfl_read_outputs(to)[["L-1"]]
  expect_setequal(lsm_key(back$content), lsm_key(tfl_read_outputs(d)[["L-1"]]$content))
})

test_that("a listing's rework (its records row's then): on the planner row, and back (#689)", {
  then <- tfl_r("dplyr::filter(SEX == \"F\")")
  step <- paste0("data <- data |>\n  ", then)
  content <- list(
    tfl_item("plan_listing", list(cols = list(
      tfl_call("listing_col", list(vars = list("USUBJID"), label = "Subject", width = 12L))))),
    tfl_item("plan_paginate_rows", list(max_rows = 20L)))
  d <- withr::local_tempdir()
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("datasets:", "  - dataset: ADAE", "    path: data/adae.rds"),
             file.path(d, "spec", "data.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_output("L-1", "listing", label = "Adverse events",
                  data = list(source = "dataset", data = "adae_sub"),
                  ard = list(analysis_data = list(list(id = "adae_sub", from = "ADAE", then = then))),
                  content = content, template = list(name = "tflspec_v1/standard_letter"))
  tfl_write_output(o, file.path(d, "spec", "outputs", "L-1.yml"))
  sh <- tfl_sheets_from_yaml(d)
  expect_identical(sh$planner$process_code[sh$planner$output_id %in% "L-1"], step)
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  back <- tfl_read_outputs(to)[["L-1"]]
  expect_identical(back$data, list(source = "dataset", data = "adae_sub"))
  expect_length(back$ard$analysis_data, 1L)
  expect_identical(as.character(back$ard$analysis_data[[1L]]$then), as.character(then))
  expect_s3_class(back$ard$analysis_data[[1L]]$then, "tfl_r")
  expect_setequal(lsm_key(back$content), lsm_key(tfl_read_outputs(d)[["L-1"]]$content))
  # the program: the rework in the records' data part, the same both ways
  code <- function(dir) tfl_content_code(tfl_read_outputs(dir)[["L-1"]], pipe = "|>", study = dir)
  expect_true(all(strsplit(step, "\n", fixed = TRUE)[[1L]] %in% code(to)))
  expect_identical(code(to), code(d))
  # a sheet's rework that is R but no one pipe on its records: the records
  # row, then a row of its code, which the listing prints (spec 9-3)
  sh$planner$process_code[sh$planner$output_id %in% "L-1"] <- "data$X <- 1"
  two <- withr::local_tempdir()
  copy_series_templates(two, series = "tflspec_v1")
  suppressMessages(tfl_yaml_from_sheets(sh, two, overwrite = TRUE))
  b2 <- tfl_read_outputs(two)[["L-1"]]
  expect_identical(b2$data, list(source = "dataset", data = "adae_sub"))
  expect_identical(b2$ard$analysis_data[[1L]], list(id = "adae_base", from = "ADAE"))
  expect_identical(b2$ard$analysis_data[[2L]][c("id", "from")], list(id = "adae_sub", from = "adae_base"))
  expect_identical(as.character(b2$ard$analysis_data[[2L]]$code),
                   paste("data <- adae_base", "data$X <- 1", "data", sep = "\n"))
})

test_that("a column given as a plain list is read as its listing_col() call", {
  call <- list(tfl_call("listing_col", list(vars = list("USUBJID"), label = "Subject", width = 12L)),
               tfl_call("listing_col", list(vars = list("AEDECOD"), label = "Term", rel_width = 2L)))
  plain <- lapply(call, function(cl) list(fn = cl$fn, args = cl$args))
  d <- lsm_study(list(tfl_item("plan_listing", list(cols = call, type = "listing"))))
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  want <- tfl_sheets_from_spec(st, outs)
  outs[["L-1"]]$content[[1L]]$args$cols <- plain
  got <- tfl_sheets_from_spec(st, outs)
  expect_identical(got$listing$listing_cols, want$listing$listing_cols)
  expect_identical(nrow(got$listing$listing_cols[got$listing$listing_cols$output_id %in% "L-1", ]), 2L)
})
