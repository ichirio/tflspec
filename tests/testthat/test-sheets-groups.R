# tfl_sheets_from_spec(groups = ): the sheets of the groups asked for are
# those of a call for all; a group not asked for is not made, nor checked

sg_groups <- c("content", "codelists", "report", "ard", "listing", "figures", "study")

# a group's sheets in a result
sg_part <- function(x, g) {
  report <- c("report", "page", "header", "footer", "titles", "footnotes", "tokens")
  switch(g,
    content = x$table[setdiff(names(x$table), c("study", "codelists", report))],
    codelists = list(x$table$codelists, x$study_codelists),
    report = c(x$table[report], x[c("planner", "templates", "template_rows", "template_maps")]),
    study = c(list(x$table$study), x[c("study", "study_options")]),
    x[[g]])
}

sg_same <- function(st, outs, label, templates = "sheet") {
  f <- function(...) suppressWarnings(tfl_sheets_from_spec(st, outs, templates = templates, ...))
  whole <- f()
  expect_identical(f(groups = sg_groups), whole, label = label)
  for (g in sg_groups) {
    one <- f(groups = g)
    expect_identical(sg_part(one, g), sg_part(whole, g), label = paste(label, g))
    expect_identical(names(one), names(whole), label = paste(label, g, "names"))
    expect_identical(names(one$table), setdiff(names(whole$table), if (g != "content") "_templates"),
                     label = paste(label, g, "sheets"))
    empty <- Filter(function(d) is.data.frame(d) && nrow(d), c(
      if (g != "content") sg_part(one, "content"), if (g != "ard") one$ard,
      if (g != "listing") one$listing, if (g != "report") list(one$planner, one$table$report),
      if (g != "codelists") sg_part(one, "codelists")))
    expect_length(empty, 0L)
  }
}

test_that("each group alone is that group of the whole, for studies of every template", {
  skip_if_not_installed("haven")
  d <- ep_study(withr::local_tempdir())
  sg_same(tfl_read_study_spec(d), tfl_read_outputs(d), "every template")
  sg_same(tfl_read_study_spec(d), tfl_read_outputs(d), "every template, expanded", templates = "expand")
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  sg_same(tfl_read_study_spec(d), tfl_read_outputs(d), "spec-yaml")
})

# how often the table check runs in `expr`
sg_checked <- function(expr) {
  n <- 0L
  real <- tflspec:::.sheets_said
  testthat::local_mocked_bindings(.sheets_said = function(...) {
    n <<- n + 1L
    real(...)
  }, .package = "tflspec")
  force(expr)
  n
}

test_that("without the content group no table is checked, but for code list rows of its labels", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  rest <- setdiff(sg_groups, "content")
  expect_gt(sg_checked(tfl_sheets_from_spec(st, outs)), 0L)
  expect_identical(sg_checked(tfl_sheets_from_spec(st, outs, groups = rest)), 0L)
  # a label of a column the plan makes is a code list row: the sheet has it
  outs[["T-14-1-1"]]$content[[2L]]$args$.stat_group <- c(n = "Count")
  whole <- tfl_sheets_from_spec(st, outs)
  expect_true("Count" %in% whole$table$codelists$label)
  expect_identical(sg_checked(one <- tfl_sheets_from_spec(st, outs, groups = "codelists")), 1L)
  expect_identical(one$table$codelists, whole$table$codelists)
  expect_identical(nrow(one$table$tables), 0L)
})
