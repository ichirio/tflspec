# A report renames a template's data row with `new_id:` (spec 1-10-17-3, SR1361;
# tflspec#1383 item E): in place, the other keys of the entry apply, what still
# reads the old id is a check error naming the new one

drn_study <- function() {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "DRN-1")
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

drn_write <- function(d, id, data, tpl = "tflspec_v1/t_hierarchy") {
  writeLines(c(paste("id:", id), "kind: table", "label: Rename", "template:", paste("  name:", tpl),
               "  population: SAF", "  by: TRT01A", "  from: ADAE", "  hierarchy: [AEBODSYS, AEDECOD]",
               "data:", data),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

drn_resolve <- function(d, id) {
  tfl_template_resolve(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))),
                       study = d)
}

drn_ids <- function(r) vapply(r$ard$analysis_data, function(e) e$id, "")

test_that("new_id renames the template's row in place; the entry's other keys apply", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl, where: !r AGE >= 65}")
  r <- drn_resolve(d, "T-1")
  expect_identical(drn_ids(r), c("my_adsl", "rec_sub"))
  row <- r$ard$analysis_data[[1L]]
  expect_match(as.character(row$where), "AGE >= 65", fixed = TRUE)
  expect_identical(as.character(row$population), "SAF")  # the template's {population} still fills
  expect_false("new_id" %in% names(row))
  expect_identical(attr(r, "renamed"), c(adsl_sub = "my_adsl"))
  # no new_id: the same rows as before, nothing recorded
  drn_write(d, "T-0", "  - {id: adsl_sub, where: !r AGE >= 65}")
  r0 <- drn_resolve(d, "T-0")
  expect_identical(drn_ids(r0), c("adsl_sub", "rec_sub"))
  expect_null(attr(r0, "renamed"))
})

test_that("new_id: a new_id of the row's own id changes nothing", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: adsl_sub}")
  expect_identical(drn_ids(drn_resolve(d, "T-1")), c("adsl_sub", "rec_sub"))
})

test_that("new_id errors: another row's id, a row not the template's, not an id", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: rec_sub}")
  expect_error(drn_resolve(d, "T-1"), "`new_id: rec_sub` (of `adsl_sub`) is the id of another data row", fixed = TRUE)
  drn_write(d, "T-2", c("  - {id: adsl_sub, new_id: b}", "  - {id: b, from: ADSL}"))
  expect_error(drn_resolve(d, "T-2"), "is the id of another data row", fixed = TRUE)
  drn_write(d, "T-3", "  - {id: my_own, new_id: other}")
  expect_error(drn_resolve(d, "T-3"), "`new_id: other` is on `id: my_own`, which is no row of the template", fixed = TRUE)
  drn_write(d, "T-4", "  - {id: adsl_sub, new_id: 'My Id'}")
  expect_error(drn_resolve(d, "T-4"), "`new_id: My Id` is not an id", fixed = TRUE)
})

test_that("rows over a rename: the old id is a check error naming the new one, all at once", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl}")
  p <- tfl_check_spec(d, adam = FALSE)
  e <- p[p$level == "error" & p$part == "template" & p$output_id == "T-1", , drop = FALSE]
  expect_true("tflspec_v1/t_hierarchy: data: rec_sub: subjects_in" %in% e$item)
  expect_true(any(grepl("`subjects_in: adsl_sub` names no data row.*the row was renamed to `my_adsl`", e$message)))
  # (the template's other readers of the old id are listed in the same run)
  expect_gt(nrow(e), 1L)
  # the renamed row's readers written anew: no error
  drn_write(d, "T-2", c("  - {id: adsl_sub, new_id: my_adsl}", "  - {id: rec_sub, subjects_in: my_adsl}"))
  p <- tfl_check_spec(d, adam = FALSE)
  e2 <- p[p$level == "error" & p$part == "template" & p$output_id == "T-2", , drop = FALSE]
  expect_false("tflspec_v1/t_hierarchy: data: rec_sub: subjects_in" %in% e2$item)
})

test_that("a records row with no subjects_in follows the renamed subjects row; code naming the old id is an error", {
  rows <- list(list(id = "adsl_sub", from = "ADSL"), list(id = "rec_sub", from = "ADAE"),
               list(id = "rec2", from = "ADAE", subjects_in = "none"), list(id = "sub2", from = "ADSL"),
               list(id = "rec3", from = "rec_sub"))
  rows[[1L]]$id <- "my_adsl"
  out <- tflspec:::.data_rows_subjects_follow(rows, c(my_adsl = "adsl_sub"))
  expect_identical(out[[2L]]$subjects_in, "my_adsl")
  expect_identical(out[[3L]]$subjects_in, "none")
  expect_null(out[[4L]]$subjects_in)   # a subject-level row
  expect_null(out[[5L]]$subjects_in)   # made from a row above
  # (another rename, or none: the rows as they are)
  expect_identical(tflspec:::.data_rows_subjects_follow(rows, c(x = "other")), rows)
  e <- structure(list(ard = list(analysis_data = list(
    list(id = "my_adsl", from = "ADSL"),
    list(id = "rec_sub", from = "ADAE", where = tfl_r("USUBJID %in% adsl_sub$USUBJID"))),
    analyses = list(list(id = "n", method = "categorical", data = "my_adsl", denominator = "adsl_sub")))),
    renamed = c(adsl_sub = "my_adsl"))
  r <- tflspec:::.tpl_dangling_rows(e, "T", "tpl")
  expect_setequal(r$item, c("tpl: data: rec_sub: R", "tpl: analysis: n: denominator"))
  expect_true(all(grepl("renamed to `my_adsl`", r$message, fixed = TRUE)))
})

test_that("a blank subjects_in keeps the same subjects after the rename (the counts are the same)", {
  skip_if_not_installed("haven")
  d <- drn_study()
  tf <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_hierarchy.yml")
  x <- readLines(tf)
  x <- x[!grepl("^    subjects_in: adsl_sub$", x)]
  writeLines(x, tf)
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl}")
  r <- drn_resolve(d, "T-1")
  rec <- r$ard$analysis_data[[2L]]
  expect_identical(rec$id, "rec_sub")
  expect_identical(rec$subjects_in, "my_adsl")
  drn_write(d, "T-0", "  - {id: adsl_sub, where: !r AGE >= 0}")
  r0 <- drn_resolve(d, "T-0")
  expect_null(r0$ard$analysis_data[[2L]]$subjects_in)   # (the default, made when the program is)
})

test_that("new_id is a key of a data row in a file and a sheet, as the user wrote it", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl, where: !r AGE >= 65}")
  o <- tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml"))
  ad <- o$ard$analysis_data[[1L]]
  expect_identical(ad$new_id, "my_adsl")
  expect_identical(ad$id, "adsl_sub")
  expect_true("new_id" %in% tflspec:::.ard_spec_sheets$analysis_data)
  expect_true("new_id" %in% tflspec:::.yaml_known_keys$data)
  dd <- tfl_arg_defs(fn = "data")
  expect_true("new_id" %in% dd$name)
  expect_true(nzchar(dd$label_ja[dd$name == "new_id"]) && nzchar(dd$help_ja[dd$name == "new_id"]))
})
