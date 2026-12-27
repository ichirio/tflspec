# Moved out of tests/testthat/test-format-sets.R (attic).

test_that("a set in a template report and in a code SPEC report gives the same digits", {
  fs_skip()
  fm <- "{\"*\": continuous_1, AGE: continuous_0, \"BSLD:sd\": 4}"
  d <- fs_study(list(
    `T-1` = fs_code_report("T-1", fm),
    `T-2` = fs_tpl_report("T-2", "tflspec_v1/t_summary", fm),
    `T-3` = fs_tpl_report("T-3", "demog", "{\"*\": continuous_1, AGE: continuous_0, BSLD: {sd: 4}}")))
  utils::capture.output(copy_series_templates(d, "tflspec_v1/t_summary"))
  dg <- fs_digits(d, c("T-1", "T-2", "T-3"))
  expect_length(dg[["T-1"]], 12L)
  expect_identical(dg[["T-2"]], dg[["T-1"]])
  expect_identical(dg[["T-3"]], dg[["T-1"]])
})

test_that("settings.params: a parameter's set through plan_digits(PARAMCD = ) (param_change)", {
  fs_skip()
  pc <- function(id, params, formats) {
    c(paste0("id: ", id), "kind: table", "label: Lab", "template:", "  name: param_change",
      "  population: SAF", "  by: TRT01A", "  data: ADLB",
      paste0("  params: ", params), paste0("  formats: ", formats),
      "page:", "  titles:", "    1: {center: Table}")
  }
  d <- fs_study(list(`L-1` = pc("L-1", "[ALT, AST]", "{\"*\": continuous_1, AST: {mean: 3}}"),
                     `L-2` = pc("L-2", "[AST]", "{mean: 2}"),
                     `L-3` = pc("L-3", "[ALT]", "{ALT: continuous_1}")),
                settings = list(format_sets = fs_sets, params = list(
                  ALT = list(label = "Alanine Aminotransferase (U/L)", format = "continuous_0"),
                  AST = list(format = "continuous_0"),
                  BILI = list(format = "continuous_1"))))
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  dg <- function(id) {
    ro <- tfl_resolve_output(outs[[id]], st)
    list(args = Filter(function(it) identical(it$fn, "plan_digits"), ro$content)[[1L]]$args,
         code = paste(suppressMessages(tfl_content_code(ro)), collapse = "\n"))
  }
  l1 <- dg("L-1")
  # the parameters it shows, each its set (BILI, not shown, is not written);
  # the report's map over the parameter's set (9 over 6)
  expect_identical(names(l1$args$PARAMCD), c("ALT", "AST"))
  expect_match(l1$code, "continuous = digset_continuous_1", fixed = TRUE)
  expect_match(l1$code, "ALT = digset_continuous_0", fixed = TRUE)
  expect_match(l1$code, "AST = replace(digset_continuous_0, \"mean\", 3)", fixed = TRUE)
  expect_silent(parse(text = l1$code))
  l2 <- dg("L-2")
  expect_identical(names(l2$args$PARAMCD), "AST")
  expect_identical(unclass(l2$args$continuous)[["mean"]], 2L)
  # the report's set for a parameter over the study's (8 over 6)
  expect_match(dg("L-3")$code, "ALT = digset_continuous_1", fixed = TRUE)
  skip_if_not_installed("rtfreporter")
  rtf <- paste(readLines(suppressWarnings(tfl_run_output("L-1", dir = d))), collapse = "\n")
  # ALT's Mean (SD) by continuous_0: one decimal, two for the SD
  alt <- sub("Parameter: AST.*$", "", rtf)
  expect_match(alt, " [0-9]+[.][0-9] [(][0-9]+[.][0-9]{2}[)]")
  # AST's mean by the report's map over its set: three decimals
  expect_match(sub("^.*Parameter: AST", "", rtf), " [0-9]+[.][0-9]{3} [(][0-9]+[.][0-9]{2}[)]")
})
