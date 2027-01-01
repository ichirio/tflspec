# tfl_spec_r_exprs(): every R expression of a SPEC, with its place, kind,
# text and parse, never run (spec 5-11-18, SR1184)

# a fictional report file of a table: its data rows, analyses and content as
# YAML lines
.exprs_draft <- function(dir, id, lines) {
  writeLines(c(sprintf("id: %s", id), "kind: table",
               "template: {name: tflspec_v1/t_summary}", "label: Fictional table", lines),
             file.path(dir, paste0(id, ".yml")))
  file.path(dir, paste0(id, ".yml"))
}

test_that("each kind of expression is a row with its place, text and parse (SR1184)", {
  d <- withr::local_tempdir()
  .exprs_draft(d, "T-1", c(
    "data:",
    "  - id: adae_sub",
    "    from: ADAE",
    "    where: !r TRTEMFL == \"Y\"",
    "    derive: 'AGEGR = ifelse(AGE >= 65, \">=65\", \"<65\") | N2 = 2'",
    "analysis:",
    "  - {id: A1, method: continuous, data: adae_sub, variables: [AGE]}"))
  r <- tfl_spec_r_exprs(d)
  expect_named(r, c("output_id", "part", "item", "kind", "text", "expr", "error", "package", "registered"))
  expect_true(all(r$output_id == "T-1"))
  # r: a `!r` value
  w <- r[r$item == "data$adae_sub$where", ]
  expect_identical(w$kind, "r")
  expect_identical(w$part, "data")
  expect_identical(w$text, "TRTEMFL == \"Y\"")
  expect_identical(w$expr[[1L]], list(quote(TRTEMFL == "Y")))
  expect_true(is.na(w$error) && is.na(w$registered))
  # field: an untagged field of R, its pieces
  v <- r[r$item == "data$adae_sub$derive", ]
  expect_identical(v$kind, "field")
  expect_named(v$expr[[1L]], c("AGEGR", "N2"))
  # name: an analysis' method
  m <- r[r$item == "analysis$A1$method", ]
  expect_identical(m$kind, "name")
  expect_identical(m$text, "continuous")
  expect_true(m$registered)
})

test_that("a figure card's text the program writes as code is a `figure` row (SR1184)", {
  d <- withr::local_tempdir()
  writeLines(c("id: F-1", "kind: figure", "label: Fictional figure",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data: [{id: adsl_sub, from: ADSL, where: 'AGE > 1'}]",
               "content:",
               "  - scale_y_continuous: {labels: 'function(x) toupper(x)'}"),
             file.path(d, "F-1.yml"))
  r <- tfl_spec_r_exprs(d)
  f <- r[r$item == "content$scale_y_continuous$args$labels", ]
  expect_identical(f$kind, "figure")
  expect_true(is.call(f$expr[[1L]][[1L]]))
  # a figure data row's field of R (#1268: rows, not steps)
  expect_identical(r$kind[r$item == "data$adsl_sub$where"], "field")
})

test_that("a list of strings in a field of R is a row a string (SR1184)", {
  d <- withr::local_tempdir()
  .exprs_draft(d, "T-5", c("data:", "  - id: a", "    from: ADSL", "    then: ['x <- nlevels(AGE)', 'x']"))
  r <- tfl_spec_r_exprs(d)
  expect_identical(r$text[r$item == "data$a$then"], c("x <- nlevels(AGE)", "x"))
})

test_that("R that does not read: `expr` NULL, the reason in `error` (SR1184)", {
  d <- withr::local_tempdir()
  .exprs_draft(d, "T-6", c("data:", "  - id: e", "    from: ADSL", "    where: 'AGE >'"))
  r <- tfl_spec_r_exprs(d)
  e <- r[r$item == "data$e$where", ]
  expect_identical(e$kind, "field")
  expect_null(e$expr[[1L]])
  expect_match(e$error, "unexpected end of input", fixed = TRUE)
})

test_that("a place that cannot be read is an `unreadable` row (SR1184)", {
  d <- withr::local_tempdir()
  .exprs_draft(d, "T-7", c("data:", "  - id: a", "    from: ADSL", "    where: 'AGE > 1'"))
  local_mocked_bindings(.r_entry_leaves = function(...) stop("a fictional failure"))
  r <- tfl_spec_r_exprs(d)
  u <- r[r$kind == "unreadable", ]
  expect_identical(u$item, "analysis")
  expect_match(u$error, "a fictional failure", fixed = TRUE)
  expect_null(u$expr[[1L]])
})

test_that("`registered`: the series' function, its package matched (SR1184)", {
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
    r <- tfl_spec_r_exprs(d)
    r[r$kind == "name", ]
  }
  r <- one("demoseries::demo_ard")
  expect_identical(r$package, "demoseries")
  expect_true(r$registered)
  # another package's function of that name: not the series'
  r <- one("otherpkg::demo_ard")
  expect_identical(r$package, "otherpkg")
  expect_false(r$registered)
  expect_false(one("base::system")$registered)
})

# The fields of a row that hold no name and no R, each with why
.exprs_no_name <- c(
  label = "free text", any_label = "free text", purpose = "free text", reason = "free text",
  missing_label = "free text, quoted in the program", note = "a person's memo, not read",
  path = "a file's path, quoted in the program", level = "a word of a dataset's level",
  type = "a word of a closed set", overall = "yes or no", optional = "yes or no",
  missing_row = "yes or no", statistics = "statistics' names, quoted in the program",
  formats = "format strings by statistic, quoted in the program",
  ref = "another report's analysis, not worked out: nothing of it is in the program")

test_that("every field of a row is listed, or holds no name and no R (SR1184)", {
  # the grammar: a report's data and analysis rows, data.yml's rows
  report <- list(data = .yaml_known_keys$data, analysis = .yaml_known_keys$analysis)
  study <- sapply(c("populations", "records", "datasets"), simplify = FALSE,
                  function(s) .spec_keys_of(paste0("data_", s)))
  expect_identical(setdiff(names(.exprs_no_name), unlist(c(report, study))), character())
  # a row with its id and the one field, filled
  row <- function(base, k) {
    base[[k]] <- switch(k, conditions = , ards = list(list(by = "ZZ")),
                        analysis_ids = list(AGE = "ZZ"), "ZZ")
    list(base)
  }
  listed <- function(r, part, k) any(grepl(paste0(part, "\\$[^$]*\\$", k, "(\\$|$)"), r$item))
  missing <- character()
  d <- withr::local_tempdir()
  for (part in names(report)) for (k in report[[part]]) {
    base <- if (part == "data") list(id = "d1", from = "ADSL") else
      list(id = "A1", method = "continuous", variables = "AGE")
    y <- list(id = "T-1", kind = "table", template = list(name = "tflspec_v1/t_summary"), label = "x")
    y[[part]] <- row(base, k)
    yaml::write_yaml(y, file.path(d, "T-1.yml"))
    if (!listed(tfl_spec_r_exprs(d), part, k)) missing <- c(missing, paste(part, k))
  }
  s <- withr::local_tempdir()
  dir.create(file.path(s, "spec"))
  writeLines(c("spec_version: 3", "study_id: DMY-001"), file.path(s, "study.yml"))
  for (part in names(study)) for (k in study[[part]]) {
    base <- if (part == "datasets") list(dataset = "ADSL") else list(id = "SAF", dataset = "ADSL")
    yaml::write_yaml(stats::setNames(list(row(base, k)), part), file.path(s, "spec", "data.yml"))
    if (!listed(tfl_spec_r_exprs(s), part, k)) missing <- c(missing, paste(part, k))
  }
  expect_identical(missing[!sub("^.* ", "", missing) %in% names(.exprs_no_name)], character())
})

test_that("ordinary ids and analysis sets are rows without an error (SR1184)", {
  d <- withr::local_tempdir()
  .exprs_draft(d, "T-8", c(
    "analysis:",
    "  - {id: ae_soc, method: continuous, variables: [AGE], population: SAF}",
    "  - {id: AE-SOC.2, parent: ae_soc, variables: [AGE], population_id: FAS}",
    "  - {id: summary, method: continuous, variables: [AGE], denominator: column}",
    "  - {id: 'ae soc', method: continuous, variables: [AGE], denominator: 86}"))
  r <- tfl_spec_r_exprs(d)
  r <- r[grepl("\\$(id|parent|population|population_id|denominator)$", r$item) & r$kind == "column", ]
  ok <- r[r$text != "ae soc", ]
  expect_setequal(ok$text, c("ae_soc", "SAF", "AE-SOC.2", "ae_soc", "FAS", "summary"))
  expect_true(all(is.na(ok$error)))
  # an id is text in the program, an analysis set a name
  expect_identical(ok$expr[[which(ok$text == "summary")]], list("summary"))
  expect_identical(ok$expr[[which(ok$text == "SAF")]], list(as.name("SAF")))
  # not an id
  expect_null(r$expr[[which(r$text == "ae soc")]])
})
