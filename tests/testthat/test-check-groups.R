# SR1388 (K31): tfl_check_spec(adam = ) says a group the column variable has in
# the data of the report's analysis set that the report's list of groups
# (its plan_levels, its code list) does not name.  Fictional data only: the
# package's sample ADSL (arms Drug X and Control).

cg_study <- function(d, study_lists = NULL) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "CG-1")
  copy_series_templates(d, series = "tflspec_v1")
  if (length(study_lists)) writeLines(c("codelists:", paste0("  ", study_lists)), file.path(d, "spec", "defaults.yml"))
  d
}

# One report of the age by arm; `extra` the lines between `analysis:` and `content:` of the report
# (a `where:`, a `codelists:`), `levels` the plan_levels line (NULL: none)
cg_report <- function(d, levels = NULL, where = NULL, codelists = NULL) {
  head <- c("spec_version: 3", "id: T-1", "kind: table", "label: Age by arm", "template:",
            "  name: [tflspec_v1/page_standard, tflspec_v1/style_table]",
            if (length(codelists)) c("codelists:", paste0("  ", codelists)),
            "analysis:", "  - id: AGE", "    label: Age", "    method: continuous", "    dataset: ADSL",
            "    variables: [AGE]", "    by: [TRT01A]", if (length(where)) paste0("    where: ", where))
  body <- c("content:", "  - table_plan:", "      cols: TRT01A", "      rows:", "        group: variable",
            if (length(levels)) c("  - plan_levels:", paste0("      TRT01A: ", levels)),
            "  - plan_cells:", "      continuous: '{mean}'", "  - plan_col_header:", "      header:",
            "        - line: '1'", "          cols: row_label", "        - line: '1'", "          cols: .values")
  writeLines(c(head, body), file.path(d, "spec", "outputs", "T-1.yml"))
  writeLines(c("outputs:", "  - id: T-1", "    kind: table", "    label: A report"), file.path(d, "spec", "toc.yml"))
}

cg_rows <- function(d, adam = TRUE) {
  old <- setwd(d)
  on.exit(setwd(old))
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = adam)))
  r[r$item %in% c("plan_levels", "codelists") & r$level %in% "warning", , drop = FALSE]
}

test_that("SR1388, K31: a group in the data that the report's plan_levels does not list is one warning naming both sides", {
  skip_on_cran()
  for (p in c("haven")) skip_if_not_installed(p)
  d <- cg_study(file.path(tempdir(), "cg-1"))
  on.exit(unlink(d, recursive = TRUE))
  # the data have Drug X and Control; the list has Drug X and Placebo
  cg_report(d, levels = "[Drug X, Placebo]")
  r <- cg_rows(d)
  expect_identical(nrow(r), 1L)
  expect_identical(r$output_id, "T-1")
  expect_match(r$message, "TRT01A: the data of the analysis set have Control that the report's `plan_levels` does not list", fixed = TRUE)
  expect_match(r$message, "it lists Placebo, which no record has", fixed = TRUE)
  expect_match(r$message, "behind the listed ones and the Total", fixed = TRUE)
  # not the check that reads no data
  expect_identical(nrow(cg_rows(d, adam = FALSE)), 0L)
})

test_that("SR1388, K31: no row for a listed group nobody has, a Total, a list that names them all, or no list", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cg_study(file.path(tempdir(), "cg-2"))
  on.exit(unlink(d, recursive = TRUE))
  for (lv in c("[Drug X, Control, Placebo]", "[Control, Drug X, Total]", "{Drug X: Active, Control: Control}", NULL)) {
    cg_report(d, levels = lv)
    expect_identical(nrow(cg_rows(d)), 0L, info = lv %||% "none")
  }
})

test_that("SR1388, K31: a report that shows some groups by its own condition says nothing", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cg_study(file.path(tempdir(), "cg-3"))
  on.exit(unlink(d, recursive = TRUE))
  # the analysis set is Drug X's: Control is not in its data
  cg_report(d, levels = "[Drug X]", where = "TRT01A == \"Drug X\"")
  expect_identical(nrow(cg_rows(d)), 0L)
  # a missing and a blank group are no group
  adsl <- tflspec:::.ai_chr(tflspec::adsl)
  adsl$TRT01A[1:2] <- c(NA, "")
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  cg_report(d, levels = "[Drug X, Control]")
  expect_identical(nrow(cg_rows(d)), 0L)
})

test_that("SR1388, K31: a code list that lacks a group says the program stops there; which list it is", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cg_study(file.path(tempdir(), "cg-4"), study_lists = "ARMS: [Drug X]")
  on.exit(unlink(d, recursive = TRUE))
  # the report's own list
  cg_report(d, codelists = "TRT01A: [Drug X]")
  r <- cg_rows(d)
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "have Control that the report's code list does not list", fixed = TRUE)
  expect_match(r$message, "The program stops at a value its code list does not have.", fixed = TRUE)
  # the study's list, by the report's reference
  cg_report(d, codelists = "TRT01A: {list: ARMS}")
  r <- cg_rows(d)
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "the study's code list `ARMS`", fixed = TRUE)
  # a list that has both: nothing
  cg_report(d, codelists = "TRT01A: [Drug X, Control]")
  expect_identical(nrow(cg_rows(d)), 0L)
})

test_that("SR1388, K31: no row for a report of any bundled template, minimal and full, nor for the package's sample", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  st <- suppressMessages(tfl_read_study_spec(d))
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  r <- suppressMessages(suppressWarnings(tfl_check_spec(st)))
  expect_identical(r$message[r$item %in% "plan_levels" & r$level %in% "warning"], character())
})

test_that("SR1388, K31: a template's table says it too, the list given in the report's content; a figure with such a code list stops, as the message says", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cg_study(file.path(tempdir(), "cg-5"))
  on.exit(unlink(d, recursive = TRUE))
  writeLines(c("spec_version: 3", "id: T-1", "kind: table", "template:", "  name: tflspec_v1/t_dm_baseline",
               "  continuous: [AGE]", "  categorical: [SEX]", "content:", "  - plan_levels:", "      TRT01A: [Drug X]"),
             file.path(d, "spec", "outputs", "T-1.yml"))
  writeLines(c("outputs:", "  - id: T-1", "    kind: table", "    label: A"), file.path(d, "spec", "toc.yml"))
  r <- cg_rows(d)
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "have Control that the report's `plan_levels` does not list", fixed = TRUE)
  # a figure's code list that lacks a group: the figure's data stop (the check's build says so)
  e <- ep_study(withr::local_tempdir())
  f <- file.path(e, "spec", "outputs", "X-f_km.yml")
  txt <- readLines(f)
  writeLines(append(txt, c("codelists:", "  TRT01A: [Placebo]"), grep("^template:", txt)[1L] - 1L), f)
  old <- setwd(e)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  r <- suppressMessages(suppressWarnings(tfl_check_spec(tfl_read_study_spec(e), build = TRUE, output_id = "X-f_km")))
  expect_match(r$message[r$level %in% "error"], "TRT01A has values its code list does not", fixed = TRUE)
})

test_that("SR1388, K31: a define's list of the column variable that lacks a group is said too, when the study puts it on its data", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- cg_study(file.path(tempdir(), "cg-6"))
  on.exit(unlink(d, recursive = TRUE))
  writeLines(c("adam_meta:", "  variables:", "    - {dataset: ADSL, variable: TRT01A, codelist: CL.ARM}",
               "  codelists:", "    - {codelist: CL.ARM, value: Drug X}"), file.path(d, "spec", "defaults.yml"))
  cg_report(d, levels = "[Drug X, Control]")
  # the study keeps the define's levels off (the default): they do not reach the program, nothing to say
  expect_identical(nrow(cg_rows(d)), 0L)
  y <- readLines(file.path(d, "study.yml"))
  writeLines(append(y, "  adam_levels: define_spec", grep("^settings:", y)), file.path(d, "study.yml"))
  r <- cg_rows(d)
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "have Control that the define's code list `CL.ARM` does not list", fixed = TRUE)
  expect_match(r$message, "The program stops at a value its code list does not have.", fixed = TRUE)
})

test_that("SR1464 SR1483, K31: a control group with no compare, three groups in the data and no list of the report's: one error with the line to write", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- file.path(tempdir(), "cg-cmp")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    a <- tflspec:::.ai_chr(getExportedValue("tflspec", x))
    y <- a$USUBJID %in% unique(tflspec::adsl$USUBJID[tflspec::adsl$TRT01A == "Drug X"])[c(TRUE, FALSE, FALSE)]
    a$TRT01A[y] <- "Drug Y"
    haven::write_xpt(a, file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "CG-2")
  copy_series_templates(d, series = "tflspec_v1")
  rep <- function(extra, lists = NULL) {
    writeLines(c("spec_version: 3", "id: T-2", "kind: table", "label: Events", if (length(lists)) c("codelists:", paste0("  ", lists)),
                 "template:", "  name: tflspec_v1/t_hierarchy", "  population: SAF", "  from: ADAE", "  by: [TRT01A]",
                 "  hierarchy: [AEBODSYS, AEDECOD]", "  ref_group: Control", extra),
               file.path(d, "spec", "outputs", "T-2.yml"))
    writeLines(c("outputs:", "  - id: T-2", "    kind: table", "    label: A report"), file.path(d, "spec", "toc.yml"))
    old <- setwd(d)
    on.exit(setwd(old))
    r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = TRUE)))
    r[r$item %in% "compare", , drop = FALSE]
  }
  r <- rep(NULL)
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_match(r$message, "Write the line `compare: \\[Drug (X|Y), Drug (X|Y)\\]`")
  # (compare written, or the report's own list: nothing)
  expect_identical(nrow(rep("  compare: [Drug X, Drug Y]")), 0L)
  expect_identical(nrow(rep(NULL, c("TRT01A:", "  - value: Control", "  - value: Drug X", "  - value: Drug Y"))), 0L)
})
