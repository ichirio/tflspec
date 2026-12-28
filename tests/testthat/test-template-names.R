# A template names its objects; a report does not rename them (spec 5-2-1-7, SR1538),
# the unknown names of a template's cards (spec 1-8-2-1, SR1536), an unused param (1-8-2-2, SR1537).

tn_report <- function(root, nm = "t_summary") {
  d <- ep_study(root)
  st <- suppressMessages(tfl_read_study_spec(d))
  f <- file.path(d, "spec", "outputs", paste0("X-", nm, ".yml"))
  tfl_write_output(ep_with_rows(tfl_report_params(tfl_read_output(f), st, "full")), f)
  list(st = st, o = tfl_read_output(f))
}

test_that("a report row of a template item's id with another name stops, and says how to mend it (SR1538)", {
  skip_on_cran()
  x <- tn_report(withr::local_tempdir())
  x$o$ard$analyses <- c(x$o$ard$analyses, list(list(id = "BIGN", name = "my_ard")))
  e <- expect_error(tfl_resolve_output(x$o, x$st), "analysis BIGN is the template's")
  expect_match(conditionMessage(e), "remove `name: my_ard`, or give your own card another id", fixed = TRUE)
  expect_match(conditionMessage(e), x$o$id, fixed = TRUE)
})

test_that("a report's own item keeps any name, and a row of a template item's id without one is merged (SR1538)", {
  skip_on_cran()
  x <- tn_report(withr::local_tempdir())
  own <- x$o
  own$ard$analyses <- c(own$ard$analyses, list(list(id = "MINE", name = "my_ard", method = "categorical",
                                                    data = "adsl_sub", variables = "SEX")))
  r <- tfl_resolve_output(own, x$st)
  expect_true("my_ard" %in% vapply(r$ard$analyses, function(a) a$name %||% "", ""))
  lab <- x$o
  lab$ard$analyses <- c(lab$ard$analyses, list(list(id = "BIGN", label = "Subjects")))
  r <- tfl_resolve_output(lab, x$st)
  expect_identical(r$ard$analyses[[1L]]$label, "Subjects")
})

test_that("a template report's stage results are the template's names; a code report's rename stays (SR1538)", {
  skip_on_cran()
  x <- tn_report(withr::local_tempdir())
  ob <- tfl_output_objects(x$o)
  res <- ob[ob$where %in% c("analysis", "content") & is.na(ob$id), , drop = FALSE]
  expect_true(nrow(res) > 0L)
  expect_false(any(res$changeable))
  expect_error(tfl_output_rename(x$o, "ard", "my_ard"), "the template's name: the report cannot change it")
  code <- tfl_output("F-1", "figure", template = NULL, content = list(
    tfl_plot("km", list(tfl_item("ggsurvfit", list(x = "fit")))),
    tfl_plot("risk", list(tfl_item("tfl_risk_panel", list(fit = "fit")))),
    tfl_item("wrap_plots", list(plots = list("km", "risk")))))
  r <- tfl_output_rename(code, "km", "km_os")
  expect_identical(r$content[[3L]]$args$plots[[1L]], "km_os")
})

# ---- SR1536: a `{name}` no param, derive or slot gives -------------------------------------

tn_def <- function(...) c(list(params = list(total_label = list(type = "string"), by = list(type = "string")),
                               derive = list(head = list(value = "{by}"))), list(...))

test_that("a `{name}` with no param, derive or slot is found, with the step and the nearest name (SR1536)", {
  y <- tn_def(content = list(list(plan_cells = list(text = "{totl_label}"), id = "cells")))
  d <- tflspec:::.tpl_undefined(y)
  expect_identical(d$name, "totl_label")
  expect_identical(d$near, "total_label")
  expect_match(d$at, "content step `cells` (plan_cells): text", fixed = TRUE)
  e <- expect_error(tflspec:::.tpl_undefined_stop(y, "tflspec_v1/t_x", "tfl_resolve_output()"), "tflspec_v1/t_x writes")
  expect_match(conditionMessage(e), "{totl_label} in content step `cells` (plan_cells): text (did you mean {total_label}?)", fixed = TRUE)
})

test_that("the slots of the run, glue and each's own names stay as they are (SR1536)", {
  y <- tn_def(
    page = list(footer = list(`1` = list(left = "{STUDY_ID}", right = "Page {PAGE} of {TOTAL_PAGES}", center = "{BOOK_PAGE}"))),
    content = list(list(plan_col_header = list(header = list(list(text = "{col}"), list(text = "({n})"), list(text = "{col1} {n1}")))),
                   list(plan_cells = list(text = "{{literal}} {by} {n} ({p}%) {mean}"))),
    analysis = list(list(id = "HR", params = c("subgroup", "where"), post = "{subgroup}", where = "{where}")))
  y$derive$items <- list(each = "{by}", to = list(fn = "x", args = list(label = "{item}", w = "{width}")))
  expect_identical(nrow(tflspec:::.tpl_undefined(y)), 0L)
})

test_that("no shipped template has a `{name}` without a param, derive or slot (SR1536)", {
  skip_on_cran()
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  expect_true(nzchar(dir))
  for (f in list.files(dir, "[.]yml$")) {
    y <- tflspec:::.tpl_def(paste0("tflspec_v1/", sub("[.]yml$", "", f)))
    expect_identical(tflspec:::.tpl_undefined(y)$name, character(), info = f)
  }
})

test_that("a report of a template with a `{name}` nothing gives stops, naming template and step (SR1536)", {
  skip_on_cran()
  root <- withr::local_tempdir()
  d <- ep_study(root)
  f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  skip_if_not(file.exists(f))
  txt <- readLines(f, warn = FALSE)
  at <- grep("col_header_off:", txt, fixed = TRUE)[1L]
  txt[at] <- sub("{total_label}", "{totl_label}", txt[at], fixed = TRUE)
  writeLines(txt, f)
  st <- suppressMessages(tfl_read_study_spec(d))
  o <- tfl_read_output(file.path(d, "spec", "outputs", "X-t_summary.yml"))
  expect_error(tfl_resolve_output(o, st), "totl_label")
})

# ---- SR1537: a param no card uses is a note -------------------------------------------------

test_that("a param that no card, derive or row uses is found; one a used derive uses is not (SR1537)", {
  y <- tn_def(content = list(list(plan_cells = list(text = "{head}"))))
  y$params$spare <- list(type = "string")
  expect_setequal(tflspec:::.tpl_unused_params(y), c("total_label", "spare"))
  y$derive$head <- list(value = "{by} {total_label} {spare}")
  expect_identical(tflspec:::.tpl_unused_params(y), character())
  y$content <- list(list(plan_cells = list(text = "x")))
  expect_setequal(tflspec:::.tpl_unused_params(y), c("by", "total_label", "spare"))
})

test_that("a param a `when:`, a check's `args:` names, or tflspec reads by itself is used (SR1537)", {
  y <- tn_def(content = list(list(plan_cells = list(text = "x"), when = list(spare = "on"))))
  y$params$spare <- list(type = "string")
  y$params$value_labels <- list(type = "map")
  y$params$checked <- list(type = "string")
  y$check <- list(list(fail = list(`if` = "x", `else` = TRUE), args = c("checked")))
  expect_setequal(tflspec:::.tpl_unused_params(y), c("total_label", "by"))
})

test_that("the shipped templates have no param nobody reads (SR1537)", {
  skip_on_cran()
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  unused <- list()
  for (f in list.files(dir, "[.]yml$")) {
    y <- tflspec:::.tpl_def(paste0("tflspec_v1/", sub("[.]yml$", "", f)))
    u <- tflspec:::.tpl_unused_params(y)
    if (length(u)) unused[[sub("[.]yml$", "", f)]] <- u
  }
  expect_identical(unused, list())
})

test_that("tfl_check_spec() notes an unused param once, on the template of the study's series (SR1537)", {
  skip_on_cran()
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  skip_if_not(file.exists(f))
  txt <- readLines(f, warn = FALSE)
  at <- grep("^params:", txt)[1L]
  txt <- append(txt, c("  spare_param:", "    type: string", "    input: text", "    description: nothing reads it."), after = at)
  writeLines(txt, f)
  st <- suppressMessages(tfl_read_study_spec(d))
  r <- suppressWarnings(suppressMessages(tfl_check_spec(st, adam = FALSE)))
  n <- r[r$level == "note" & grepl("spare_param", r$item), , drop = FALSE]
  # (once on the template; the templates that extend it have the param too, and say so on their own file)
  expect_identical(sum(n$item == "t_summary.yml: spare_param"), 1L)
  expect_false(any(grepl("value_labels", r$item)))
})

# ---- SR0073: a param's `step:` is written and names a step ------------------------------------

test_that("tfl_check_spec() says a param with no `step:` or with a word that is no step, naming template and param (SR0073)", {
  skip_on_cran()
  d <- ep_study(withr::local_tempdir())
  f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  skip_if_not(file.exists(f))
  txt <- readLines(f, warn = FALSE)
  at <- grep("^params:", txt)[1L]
  txt <- append(txt, c("  no_step:", "    type: string", "    input: text", "  odd_step:", "    type: string",
                       "    input: text", "    step: contents"), after = at)
  writeLines(txt, f)
  st <- suppressMessages(tfl_read_study_spec(d))
  r <- suppressWarnings(suppressMessages(tfl_check_spec(st, adam = FALSE)))
  row <- function(item) r$message[r$level == "error" & r$item %in% item]
  expect_identical(row("t_summary.yml: no_step"),
                   paste0("`tflspec_v1/t_summary`: the param `no_step` has no `step:`: write `step:` and one of ",
                          "data, analysis, content, page (the step where a person sets it)."))
  expect_identical(row("t_summary.yml: odd_step"),
                   paste0("`tflspec_v1/t_summary`: the param `odd_step` has `step: contents`: it is one of ",
                          "data, analysis, content, page."))
})

test_that("the shipped templates' params, merged along extends:, all have a step (SR0073)", {
  files <- list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "[.]yml$")
  expect_gt(length(files), 0L)
  for (f in files) {
    y <- .tpl_def(paste0("tflspec_v1/", sub("[.]yml$", "", f)), NULL)
    expect_identical(.tpl_step_problems(y)$name, character(), info = f)
  }
})
