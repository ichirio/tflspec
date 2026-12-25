# 1-8-18 (SR1406): min: and max: in a number argument's definition, both ends
# inside, either alone; a value outside is an error naming the template, the
# argument and the range.  The test-only series tflspec_chain.

ar_dir <- function() normalizePath(test_path("fixtures", "series"), winslash = "/")
# a copy of tflspec_chain in a temporary series folder with `extra` more
# definitions (name -> lines); the option pointed at it
local_chain_copy <- function(extra = list(), env = parent.frame()) {
  root <- withr::local_tempdir("chain", .local_envir = env)
  d <- file.path(root, "tflspec_chain")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  src <- file.path(ar_dir(), "tflspec_chain")
  file.copy(file.path(src, "series.yml"), d)
  file.copy(list.files(file.path(src, "templates"), full.names = TRUE), file.path(d, "templates"))
  for (n in names(extra)) writeLines(extra[[n]], file.path(d, "templates", paste0(n, ".yml")))
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"), .local_envir = env)
  d
}
ch_report <- function(template, ...) {
  list(id = "T-1", kind = "table", label = "A table",
       template = c(list(name = paste0("tflspec_chain/", template)), list(...)))
}

test_that("SR1406 1-8-18: a template argument's min: and max: are read, and a value outside is an error that names the argument and the range", {
  local_chain_copy(list(ranged = c(
    "name: ranged", "label: Ranged", "extends: base", "params:",
    "  rows: {type: number, input: text, default: 10, min: 1, max: 100, step: content, tier: other, description: Rows a page.}",
    "  from_one: {type: integer, input: text, default: 5, min: 1, step: content, tier: other, description: At least one.}")))
  d <- tfl_arg_defs(template = "tflspec_chain/ranged")
  expect_identical(c(d$min[d$name == "rows"], d$max[d$name == "rows"]), c(1, 100))
  expect_true(is.na(d$max[d$name == "from_one"]))
  expect_true(is.na(d$min[d$name == "by"]))
  r <- function(...) tfl_template_resolve(ch_report("ranged", by = "TRT01A", ...))
  expect_no_error(r(rows = 1))
  expect_no_error(r(rows = 100))
  expect_no_error(r(from_one = 1000))
  expect_error(r(rows = 0), "ranged's rows is a number from 1 to 100; the report gives 0.", fixed = TRUE)
  expect_error(r(rows = 101), "from 1 to 100; the report gives 101", fixed = TRUE)
  expect_error(r(from_one = 0), "ranged's from_one is a number at least 1; the report gives 0.", fixed = TRUE)
  # the field's check says it the same way
  p <- .arg_type_problem(101, "number", "rows", min = 1, max = 100)
  expect_match(as.character(p), "`rows` takes a number from 1 to 100, not \"101\".", fixed = TRUE)
  expect_null(.arg_type_problem(100, "number", "rows", min = 1, max = 100))
  expect_null(.arg_type_problem(5, "number", "rows"))
})

test_that("SR1406 1-8-18: min: and max: are numbers, for a number argument, min not above max", {
  d <- function(def) tflspec:::.arg_row("x", def, "content", "tpl: x")
  expect_error(d(list(type = "string", min = 1, input = "text", description = "x")), "min and max are for a number", fixed = TRUE)
  expect_error(d(list(type = "number", min = 5, max = 1, input = "text", description = "x")), "min (5) is above max (1)", fixed = TRUE)
  expect_error(d(list(type = "number", min = "a", input = "text", description = "x")), "min is one number", fixed = TRUE)
})
