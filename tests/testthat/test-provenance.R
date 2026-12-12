# Where each argument comes from (tfl_resolve_output(provenance = TRUE)),
# one item's code / written arguments / own part, the schema's formals,
# and a study part written back.

prov_study <- function() {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  # (the layer between the study's standard_table_style and the report: a style of
  # its copy of the series, tight_table, whose cards come after the
  # standard's -- canon 12-01 :515, the styles are definitions in the series)
  writeLines(c("name: tight_table", "label: Tight table", "extends: [standard_letter, standard_table_style]", "content:",
               "  - id: tight_cells", "    plan_cells: {continuous: {n: '{N}'}}",
               "  - id: tight_digits", "    plan_digits: {AGE: 1}"),
             file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates", "tight_table.yml"))
  d
}

test_that("provenance: argument by argument, and the item below", {
  d <- prov_study()
  st <- tfl_read_study_spec(d)
  o <- spec_output("table", "T",
                  content = list(tfl_item("table_plan", list(cols = "TRT01A")),
                                 tfl_item("plan_cells", list(default = "{n}"))),
                  template = list(name = "tflspec_v1/tight_table"))
  r <- tfl_resolve_output(o, st, provenance = TRUE)
  pc <- Filter(function(it) it$fn == "plan_cells", r$content)[[1L]]
  expect_identical(pc$arg_from[["default"]], "own")
  expect_identical(pc$arg_from[["continuous"]], "style:tight_table")
  expect_identical(pc$arg_from[["categorical"]], "defaults")
  expect_identical(pc$below$args$continuous, list(n = "{N}"))
  expect_null(pc$below$args$default)
  dg <- Filter(function(it) it$fn == "plan_digits", r$content)[[1L]]
  expect_identical(unname(dg$arg_from), "style:tight_table")
  tp <- Filter(function(it) it$fn == "table_plan", r$content)[[1L]]
  expect_null(tp$below)
  # without it, nothing is added
  r0 <- tfl_resolve_output(o, st)
  expect_null(r0$content[[1L]]$arg_from)
  expect_identical(lapply(r0$content, `[[`, "args"), lapply(r$content, `[[`, "args"))
})

test_that("tfl_item_code() / tfl_item_written() / tfl_item_own()", {
  it <- tfl_item("plan_cells", list(continuous = list(n = "{N}"), default = "{n}"))
  expect_identical(tfl_item_code(it), 'plan_cells(continuous = list(n = "{N}"), default = "{n}")')
  expect_identical(tfl_item_written(it), c("continuous", "default"))
  expect_identical(tfl_item_written(tfl_item("plan_titles", list(titles = list("A")))), "...")
  below <- tfl_item("plan_cells", list(default = "{n}", categorical = "{n} ({p})"), from = "defaults")
  own <- tfl_item_own(it, below)
  expect_identical(names(own$args), c("continuous", "categorical"))
  expect_s3_class(own$args$categorical, "tfl_unset")
  # another verb: the same as below is no own item; different, the item whole
  expect_null(tfl_item_own(tfl_item("plan_paginate_rows", list(max_rows = 30L)),
                           tfl_item("plan_paginate_rows", list(max_rows = 30), from = "defaults")))
  w <- tfl_item_own(tfl_item("plan_paginate_rows", list(max_rows = 22L, split = "group_force")),
                    tfl_item("plan_paginate_rows", list(max_rows = 30L), from = "defaults"))
  expect_identical(w$args$max_rows, 22L)
  expect_identical(tfl_item_own(it)$from, "own")
  expect_error(tfl_item_own(it, tfl_item("plan_digits", list())), "is a plan_digits item")
})

test_that("tfl_schema(): the function's formals and the required ones", {
  e <- tfl_schema("plan_paginate_rows")
  expect_true("max_rows" %in% e$formals)
  expect_false(any(c(".plan", "plan", "x") %in% e$formals))
  expect_identical(e$required, character())
  skip_if_not_installed("ggplot2")
  expect_true("yintercept" %in% tfl_schema("geom_hline")$required)
})

test_that("tfl_write_study_part(): each part written back reads the same", {
  # (the study's whole defaults.yml: a set of styles there is an old form)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "spec"))
  file.copy(system.file("extdata", "spec-yaml", "defaults.yml", package = "tflspec"),
            file.path(d, "spec"))
  st <- tfl_read_study_spec(d)
  t <- withr::local_tempdir()
  st2 <- st
  st2$dir <- t
  tfl_write_study_part(st2, "options")
  back <- tfl_read_study_spec(t)
  expect_identical(back$options, st$options)
  # (spec/defaults.yml is no builder's to write: the study's page and cards
  # are its copy of the series)
  expect_error(tfl_write_study_part(st2, "defaults"), "no builder writes here", fixed = TRUE)
  # (a pattern file is an old form)
  expect_error(tfl_write_study_part(st2, "patterns", name = "Tight"), class = "tflspec_old_form")
})

test_that("tfl_item_own() keeps a card's id: and its `!unset` mark", {
  it <- tfl_item("plan_cells", list(categorical = "{n}", na = "-"))
  it$id <- "cells"
  expect_identical(tfl_item_own(it)$id, "cells")
  below <- tfl_item("plan_cells", list(categorical = "{n} ({p})"), from = "defaults")
  expect_identical(tfl_item_own(it, below)$id, "cells")
  # a verb of fixed arguments: the item whole, or its own `!unset` arguments
  pr <- tfl_item("plan_paginate_rows", list(max_rows = 22L))
  pr$id <- "paginate"
  expect_identical(tfl_item_own(pr, tfl_item("plan_paginate_rows", list(max_rows = 30L)))$id, "paginate")
  bl <- tfl_item("plan_blanks", list(first = tfl_unset()))
  bl$id <- "blanks"
  expect_identical(tfl_item_own(bl, tfl_item("plan_blanks", list(first = TRUE)))$id, "blanks")
  # a card the report takes away (`- plan_stub: !unset`, `id: stub`): whole
  un <- tfl_item("plan_stub", list())
  un$unset <- TRUE
  un$id <- "stub"
  for (b in list(NULL, tfl_item("plan_stub", list(name = "row_label"), from = "defaults"))) {
    o <- tfl_item_own(un, b)
    expect_true(isTRUE(o$unset))
    expect_identical(o$id, "stub")
    expect_identical(o$args, list())
  }
})
