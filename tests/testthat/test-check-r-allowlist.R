# tfl_check_r_allowlist(): the R functions an AI-written report SPEC draft
# may use (spec 5-11-18, SR1170-SR1182), checked against
# inst/spec/ai_r_allowlist.csv without running the R

# a fictional draft file of a table: its data rows, analyses and content as
# YAML lines
.allow_draft <- function(dir, id, lines) {
  writeLines(c(sprintf("id: %s", id), "kind: table",
               "template: {name: tflspec_v1/tflspec_summary}", "label: Fictional table", lines),
             file.path(dir, paste0(id, ".yml")))
  file.path(dir, paste0(id, ".yml"))
}

test_that("a draft that uses allowed functions passes (SR1170, SR1172, SR1173)", {
  d <- withr::local_tempdir()
  .allow_draft(d, "T-1", c(
    "data:",
    "  - id: adsl_sub",
    "    from: ADSL",
    "    population: SAF",
    "    derive: 'AGEGR = ifelse(AGE >= 65, \">=65\", \"<65\")'",
    "  - id: adae_sub",
    "    from: ADAE",
    "    subjects_in: adsl_sub",
    "    where: !r TRTEMFL == \"Y\" & !is.na(AEDECOD)",
    "analysis:",
    "  - {id: A1, method: categorical, data: adae_sub, by: [TRT01A], variables: [AEDECOD]}",
    "  - {id: A2, method: continuous, data: adsl_sub, by: [TRT01A], variables: [AGE],",
    "     args: !r 'statistic = list(AGE = c(\"N\", \"mean\"))'}",
    "content:",
    "  - plan_filter: {where: !r 'dplyr::between(p, 0, 1)'}"))
  expect_identical(nrow(tfl_check_r_allowlist(d)), 0L)
  # the table: one file, its columns (SR1171)
  a <- tfl_ai_r_allowlist()
  expect_named(a, c("package", "name", "match", "rule", "use", "note"))
  expect_true(all(a$rule %in% c("allow", "deny")))
})

test_that("each kind of problem is an error row with the function and the place (SR1177-SR1182, SR1175)", {
  d <- withr::local_tempdir()
  withr::local_language("en")
  .allow_draft(d, "T-2", c(
    "data:",
    "  - id: adae_sub",
    "    from: ADAE",
    "    where: !r TRTEMFL == \"Y\" & nchar(readLines(\"x.txt\")) > 0",
    "  - id: b",
    "    from: ADSL",
    "    derive: 'X = stats::filter(AGE) | Y = (f)(AGE) | Z = dplyr::coalesce(AGE, system)'",
    "  - id: c",
    "    from: ADSL",
    "    then: 'filter <- 3'",
    "  - id: e",
    "    from: ADSL",
    "    where: 'AGE >'",
    "  - id: g",
    "    from: ADSL",
    "    where: !r 'nchar(Sys.getenv(\"HOME\")) > 0'"))
  r <- tfl_check_r_allowlist(d)
  shown <- paste(r$item, r$message, sep = ": ", collapse = "\n")
  expect_true(all(r$level == "error"), info = shown)
  expect_true(all(r$output_id == "T-2"), info = shown)
  has <- function(item, text) any(r$item == item & grepl(text, r$message, fixed = TRUE))
  # a function the table denies, by name and place (SR1177)
  expect_true(has("data$adae_sub$where", "`readLines()`"), info = shown)
  expect_true(has("data$adae_sub$where", "(data$adae_sub$where)"), info = shown)
  # deny over a prefix (Sys.*: SR1175)
  expect_true(has("data$g$where", "`Sys.getenv()` may not be used"), info = shown)
  # `pkg::fn` as the pair (SR1178)
  expect_true(has("data$b$derive", "`stats::filter()`"), info = shown)
  # a call of something that is not a name (SR1179)
  expect_true(has("data$b$derive", "`(f)(AGE)`"), info = shown)
  # a denied name as a value (SR1180)
  expect_true(has("data$b$derive", "`system` is a function"), info = shown)
  # a value given to an allowed name (SR1181)
  expect_true(has("data$c$then", "gives a value to `filter`"), info = shown)
  # R that does not read (SR1182)
  expect_true(has("data$e$where", "does not read as R"), info = shown)
})

test_that("a field that names a function: registered ones pass, denied ones fail (SR1174)", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "demo_v1", "R"), recursive = TRUE)
  writeLines(c("name: demo_v1", "package: demoseries"), file.path(root, "demo_v1", "series.yml"))
  writeLines(c(
    "#' A fictional ARD of a series",
    "#' @param data The rows.",
    "#' @param variables The variables.",
    "#' @section tflspec:",
    "#' ```yaml",
    "#' description: \"A fictional ARD.\"",
    "#' stage: ard",
    "#' ```",
    "demo_ard <- function(data, variables) NULL"),
    file.path(root, "demo_v1", "R", "demo_ard.R"))
  withr::local_options(tflspec.series_dir = root)
  d <- withr::local_tempdir()
  one <- function(method) {
    writeLines(c("id: T-3", "kind: table", "template: {name: demo_v1/demo_table}", "label: Fictional",
                 "analysis:", sprintf("  - {id: A1, method: '%s', variables: [AGE]}", method)),
               file.path(d, "T-3.yml"))
    tfl_check_r_allowlist(d)
  }
  # the series' function: not in the table, registered
  expect_identical(nrow(one("demoseries::demo_ard")), 0L)
  # a method of the core series
  expect_identical(nrow(one("continuous")), 0L)
  # a denied function
  r <- one("base::system")
  expect_identical(r$item, "analysis$A1$method")
  expect_match(r$message, "`base::system()` may not be used", fixed = TRUE)
})

test_that("tfl_check_spec() does not run the check: a person's SPEC has no limit (SR1176)", {
  skip_if_not_installed("haven")
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "RP-1")
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  f <- file.path(d, "spec", "outputs", "T-H.yml")
  tfl_write_output(tfl_output("T-H", "table", common = list(population = "SAF"),
    template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE", categorical = "SEX")),
    content = list(tfl_item("plan_filter", list(where = tfl_r("nchar(Sys.getenv('HOME')) > 0"))))), f)
  p <- tfl_check_spec(d)
  expect_false(any(grepl("AI-written draft", p$message, fixed = TRUE)))
  # the same file as an AI draft: the check finds it
  expect_true(any(grepl("`Sys.getenv()`", tfl_check_r_allowlist(f)$message, fixed = TRUE)))
})

test_that("a draft the report reader refuses is still checked, as its YAML reads (SR1173)", {
  d <- withr::local_tempdir()
  writeLines(c("id: Table 1.1", "kind: table", "label: Fictional",
               "analysis:", "  - {id: A1, method: continuous, variables: [AGE], where: 'nchar(Sys.getenv(\"X\")) > 0'}"),
             file.path(d, "T-9.yml"))
  r <- tfl_check_r_allowlist(d)
  expect_identical(r$item, "analysis$A1$where")
  expect_match(r$message, "`Sys.getenv()`", fixed = TRUE)
})
