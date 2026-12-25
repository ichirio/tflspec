# The check's three levels (ERROR / WARNING / OK, 2026-10-29), a report at a
# time, what is to confirm apart, and the text that asks the agent to fix a
# draft; a file that cannot be read stops no other report.

cl_study <- function(root) {
  skip_if_not_installed("haven")
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  chr <- function(x) if (is.factor(x)) as.character(x) else x
  haven::write_xpt(as.data.frame(lapply(adsl, chr)), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "EX-1")
  copy_init_series(d)
  an <- list(id = "AGE", method = "cards::ard_summary", data = "adsl_sub", by = "TRT01A", variables = "AGE")
  ok <- tfl_set_report_set(spec_output("table", "T-OK", label = "Age",
    ard = list(analysis_data = list(list(id = "adsl_sub", from = "ADSL", population = "SAF")),
               analyses = list(an)),
    content = list(tfl_item("table_plan", list(cols = "TRT01A", rows = "variable")),
                   tfl_item("plan_cells", list(continuous = "{mean} ({sd})"))),
    page = list(titles = list("1" = list(center = "Table 1")))), "SAF")
  tfl_write_output(ok, file.path(d, "spec", "outputs", "T-OK.yml"))
  d
}

test_that("SR0413 a file that cannot be read is an error of that report alone; the levels by report", {
  skip_on_cran()
  d <- cl_study(withr::local_tempdir())
  writeLines(c("id: T-BAD", "kind: table", "label: [unclosed"), file.path(d, "spec", "outputs", "T-BAD.yml"))
  # a report whose content item the schema refuses
  o <- tfl_read_output(file.path(d, "spec", "outputs", "T-OK.yml"))
  o$id <- "T-ERR"
  o$content[[1L]]$args$nope <- 1
  o$ai <- list(confirm = list(list(where = "content", item = "plan_cells", why = "the denominator")))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-ERR.yml"))
  p <- tfl_check_spec(d)
  expect_setequal(attr(p, "ids"), c("T-OK", "T-ERR", "T-BAD"))
  expect_true(any(p$output_id == "T-BAD" & p$part == "file" & p$level == "error" &
                    grepl("cannot be read", p$message)))
  expect_true(any(p$output_id == "T-ERR" & p$level == "error" & grepl("nope", p$item)))
  expect_true(any(p$output_id == "T-ERR" & p$level == "check"))
  expect_false(any(p$output_id == "T-OK" & p$level %in% c("error", "warning")))
  r <- tfl_check_reports(p)
  lv <- stats::setNames(r$level, r$output_id)
  expect_identical(lv[["T-OK"]], "OK")
  expect_identical(lv[["T-ERR"]], "ERROR")
  expect_identical(lv[["T-BAD"]], "ERROR")
  expect_identical(r$confirms[r$output_id == "T-ERR"], 1L)
  expect_match(r$confirm[r$output_id == "T-ERR"], "the denominator", fixed = TRUE)
  expect_true(is.na(r$confirm[r$output_id == "T-OK"]))
  # the text for the agent: the ERROR reports, their file, their problems
  fx <- tfl_check_fix_text(p)
  expect_setequal(names(fx), c("T-ERR", "T-BAD"))
  expect_match(fx[["T-ERR"]], "spec/outputs/T-ERR.yml", fixed = TRUE)
  expect_match(fx[["T-ERR"]], "ai/instructions-table.md", fixed = TRUE)
  expect_match(fx[["T-ERR"]], "- ERROR (content, table_plan(nope))", fixed = TRUE)
  expect_false(grepl("the denominator", fx[["T-ERR"]], fixed = TRUE))
  expect_match(fx[["T-BAD"]], "cannot be read", fixed = TRUE)
  ja <- tfl_check_fix_text(p, language = "ja", output_id = "T-BAD")
  expect_identical(names(ja), "T-BAD")
  expect_match(ja[["T-BAD"]], "下書き `spec/outputs/T-BAD.yml`", fixed = TRUE)
  expect_identical(length(tfl_check_fix_text(p, output_id = "T-OK")), 0L)
  # (a draft with warnings only is not refused: said so, the rest of the text the same)
  expect_match(fx[["T-ERR"]], "the check refused it.", fixed = TRUE)
  w <- p
  w$level[w$output_id %in% "T-ERR" & w$level == "error"] <- "warning"
  en <- tfl_check_fix_text(w, output_id = "T-ERR")[["T-ERR"]]
  expect_match(en, "`spec/outputs/T-ERR.yml` (T-ERR): the check found what follows.", fixed = TRUE)
  expect_identical(sub("the check found what follows", "the check refused it", gsub("- WARNING", "- ERROR", en, fixed = TRUE), fixed = TRUE),
                   fx[["T-ERR"]])
  expect_match(tfl_check_fix_text(w, language = "ja", output_id = "T-ERR")[["T-ERR"]], "を直してください。チェックで次のことが見つかりました。", fixed = TRUE)
  # the study's reports still read for the programs: the bad file left out, with a warning
  expect_warning(outs <- tfl_read_outputs(d, skip_bad = TRUE), "T-BAD.yml")
  expect_setequal(names(outs), c("T-OK", "T-ERR"))
  expect_error(tfl_read_outputs(d))
})

test_that("the study's rounding (options.yml rounding:) holds for an in-process build: a half away from zero", {
  skip_on_cran()
  d <- cl_study(withr::local_tempdir())
  st <- tfl_read_study_spec(d)
  expect_identical(tflspec:::.study_rounding(st), "sas")
  old <- options(rtfreporter.rounding = "r")
  on.exit(options(old), add = TRUE)
  op <- tflspec:::.study_rounding_option(st)
  expect_identical(getOption("rtfreporter.rounding"), "sas")
  options(op)
  expect_identical(getOption("rtfreporter.rounding"), "r")
  # a study that says none: the default (SR0357), the session's put back
  st <- tfl_study_rounding(st, NULL)
  options(rtfreporter.rounding = "sas")
  op <- tflspec:::.study_rounding_option(st)
  expect_identical(getOption("rtfreporter.rounding"), tflspec:::.rounding_default())
  options(op)
  expect_identical(getOption("rtfreporter.rounding"), "sas")
})
