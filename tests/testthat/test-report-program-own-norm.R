# A table normalized in its data part (its Rework makes `data`): the report
# part's plan is its definition's -- its template's chain with the study's
# series copy (the look cards) -- from `data`, never the sheets' rows, which
# hold no look since #1078 (the sheets hold reports only)

test_that("a table normalized in its data part writes its definition's plan from data", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  s <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-14-1-1"]]
  r <- list(id = "T-14-1-1", type = "table", program = "T-14-1-1.R", file = "T-14-1-1.rtf",
            output = o, spec_output = o, ard_object = "ard",
            process = "data <- normalize_ard(ard)\ndata$label <- trimws(data$label)")
  code <- unlist(strsplit(tfl_report_program(r, study = s, date = as.Date("2026-01-01"),
                                             generator = "tflspec 0.0.0"), "\n", fixed = TRUE))
  # the plan starts from the data the data part made
  at <- grep("^plan <- table_plan\\(data", code)
  expect_length(at, 1L)
  plan <- code[at:length(code)]
  # (to its first blank line, or the program's end)
  plan <- plan[seq_len(match(TRUE, !nzchar(trimws(plan)), nomatch = length(plan) + 1L) - 1L)]
  # the series copy's look cards, as the report's own resolve gives them
  for (fn in c("plan_cells", "plan_col_header", "plan_stub", "plan_blanks", "plan_style")) {
    expect_true(any(grepl(fn, plan, fixed = TRUE)), info = fn)
  }
  # no second normalization in the plan's pipe
  expect_false(any(grepl("normalize_ard(", plan, fixed = TRUE)))
  # the Rework is written once, in the data part
  expect_identical(sum(grepl("trimws(data$label)", code, fixed = TRUE)), 1L)
})
