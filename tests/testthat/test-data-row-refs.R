# A template report's data rows whose references name no row: a check
# error naming the row and the id (tflplanner 3-6-6-2: a template row's id
# is editable; tflspec#1383 E, spec 1-10-17 SR1332)

drr_study <- function() {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "DRR-1")
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

# a t_hierarchy report whose own data rows are `data`
drr_write <- function(d, id, data, kind = "table", tpl = c("  name: tflspec_v1/t_hierarchy",
                      "  population: SAF", "  by: TRT01A", "  from: ADAE",
                      "  hierarchy: [AEBODSYS, AEDECOD]")) {
  writeLines(c(paste("id:", id), paste("kind:", kind), "label: Refs", "template:", tpl, "data:", data),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

drr_errors <- function(d) {
  p <- tfl_check_spec(d, adam = FALSE)
  p[p$level == "error" & p$part == "template" & grepl(": data: ", p$item, fixed = TRUE), , drop = FALSE]
}

test_that("a renamed template row: the rows that name its old id are errors naming row and id", {
  skip_if_not_installed("haven")
  d <- drr_study()
  # the subjects' row renamed: rec_sub's subjects_in names the old id
  drr_write(d, "T-1", c("  - !unset {id: adsl_sub}", "  - {id: subj, from: ADSL, population: SAF}"))
  # an id no row has: in join, in from (a row's name), in subjects_in
  drr_write(d, "T-2", "  - {id: rec_sub, join: {data: nope, vars: [AGE]}}")
  drr_write(d, "T-3", "  - {id: rec2, from: rec_gone}")
  drr_write(d, "T-4", "  - {id: rec_sub, subjects_in: subj_gone}")
  # a renamed row whose readers follow: no error
  drr_write(d, "T-5", c("  - !unset {id: adsl_sub}", "  - {id: subj, from: ADSL, population: SAF}",
                        "  - {id: rec_sub, subjects_in: subj}"))
  e <- drr_errors(d)
  expect_identical(e$output_id, c("T-1", "T-2", "T-3", "T-4"))
  expect_identical(e$item, paste0("tflspec_v1/t_hierarchy: data: ",
                                  c("rec_sub: subjects_in", "rec_sub: join", "rec2: from", "rec_sub: subjects_in")))
  expect_match(e$message[1L], "data row `rec_sub`: `subjects_in: adsl_sub` names no data row", fixed = TRUE)
  expect_match(e$message[2L], "`join: nope`", fixed = TRUE)
  expect_match(e$message[3L], "`from: rec_gone`", fixed = TRUE)
  expect_match(e$message[4L], "`subjects_in: subj_gone`", fixed = TRUE)
})

test_that("a figure's flat data rows are checked the same; a dataset in from is no row", {
  skip_if_not_installed("haven")
  d <- drr_study()
  km <- c("  name: tflspec_v1/f_km", "  population: FAS", "  by: TRT01P", "  param: OS")
  drr_write(d, "F-1", c("  - !unset {id: adsl_sub}", "  - {id: subj, from: ADSL, population: FAS}"),
            kind = "figure", tpl = km)
  e <- drr_errors(d)
  expect_true("tflspec_v1/f_km: data: adtte_sub: subjects_in" %in% e$item)
  # (from: a study dataset, in any case, or a row: none)
  rows <- list(list(id = "a", from = "adsl"), list(id = "b", from = "ADAE"), list(id = "c", from = "a"))
  expect_length(tflspec:::.tpl_row_refs_dangling(rows, c("ADSL", "ADAE"))$item, 0L)
  expect_identical(tflspec:::.tpl_row_refs_dangling(rows, "ADAE")$item, "data: a: from")
})
