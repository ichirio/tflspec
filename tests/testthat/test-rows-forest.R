# Rows of chapter 3 that no test named (f_forest_hr): one basic check each,
# on the sample data (fictional).

rf_lines <- c("  population: ITT", "  param: OS", "  by: TRT01A", "  ref_group: Control",
              "  subgroup_vars: [SEX]", "  conditions:",
              "    - {subgroup: SEX, subgroup_lvl: F, where: \"SEX == 'F'\"}",
              "    - {subgroup: SEX, subgroup_lvl: M, where: \"SEX == 'M'\"}")

rf_study <- function(lines = rf_lines, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  data <- tplfig_study(d, c("adsl", "adtte"), "FR-1")
  f <- file.path(d, "spec", "outputs", "F-FR.yml")
  writeLines(c("id: F-FR", "kind: figure", "label: Forest", "template:",
               "  name: tflspec_v1/f_forest_hr", lines), f)
  list(dir = d, data = data, file = f, study = tfl_read_study_spec(d))
}

rf_skip <- function() {
  skip_on_cran()
  for (p in c("cards", "cardx", "survival", "broom.helpers", "patchwork", "haven")) skip_if_not_installed(p)
}

rf_resolved <- function() {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(c("id: F-9", "kind: figure", "label: Forest", "template:",
               "  name: tflspec_v1/f_forest_hr", rf_lines), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

test_that("SR0826 f_forest_hr draws the hazard ratio of the whole and of each subgroup level", {
  rf_skip()
  s <- rf_study()
  ard <- suppressMessages(tfl_build_ard(s$study, s$dir, output_id = "F-FR", save = FALSE))
  p <- suppressMessages(tfl_content_run(tfl_resolve_output(tfl_read_output(s$file), s$study),
                                        list(ard = as.data.frame(ard)), study = s$study))
  expect_true(inherits(p, "ggplot") || inherits(p, "patchwork"))
  # a point for the whole and for each of the two levels: three rows
  ys <- lapply(ggplot2::ggplot_build(p)$data, function(d) if (all(c("x", "y") %in% names(d))) unique(d$y))
  expect_gte(max(lengths(ys)), 3L)
})

test_that("SR0827 f_forest_hr extends page_standard and style_figure", {
  d <- file.path(tfl_series_dir("tflspec_v1"), "templates")
  expect_identical(.series_read_yaml(file.path(d, "f_forest_hr.yml"))$extends, c("page_standard", "style_figure"))
})

test_that("SR0829 f_forest_hr's data: the subjects' row and the records' row with the group and subgroup variables", {
  o <- rf_resolved()
  expect_identical(vapply(o$data, `[[`, "", "id"), c("adsl_sub", "adtte_sub"))
  r <- o$data[[2L]]
  expect_identical(r$subjects_in, "adsl_sub")
  expect_identical(r$add, c("TRT01A", "SEX"))
  expect_identical(as.character(r$where), "PARAMCD == \"OS\"")
  # the reference group is made the first level
  expect_match(as.character(r$then), "tfl_check_ref(\"TRT01A\", \"Control\"", fixed = TRUE)
})

test_that("SR0831 f_forest_hr's analyses: BIGN and HR (a Cox regression, exponentiated)", {
  o <- rf_resolved()
  a <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, `[[`, "", "id"))
  expect_identical(names(a), c("BIGN", "HR"))
  expect_identical(a$HR$method, "regression")
  expect_match(as.character(a$HR$args), "method = \"coxph\"", fixed = TRUE)
  expect_match(as.character(a$HR$args), "exponentiate = TRUE", fixed = TRUE)
})

test_that("SR0832 f_forest_hr's HR is analysed for the whole first, then once for each condition", {
  rf_skip()
  s <- rf_study()
  ard <- suppressMessages(tfl_build_ard(s$study, s$dir, output_id = "F-FR", save = FALSE))
  hr <- ard[ard$analysis_id == "HR", , drop = FALSE]
  lvl <- unique(vapply(hr$group2_level, function(x) as.character(x[[1L]]), ""))
  expect_identical(lvl, c("ALL", "F", "M"))
})

test_that("SR1470 forest_hr stops on more rows than one page holds, naming the rows and compare_layout = \"pages\"", {
  rf_skip()
  arms <- c("P", LETTERS[1:11])
  d <- fc_data(1200L, arms)
  e <- tryCatch(tflspec::forest_hr(fc_ard(d), list()), error = function(e) conditionMessage(e))
  expect_match(e, "11 comparisons of ", fixed = TRUE)
  expect_match(e, "compare_layout = \"pages\"", fixed = TRUE)
})
