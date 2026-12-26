# The card table of display attributes, inst/spec/arg_tiers.csv (spec
# 1-22-8-1 SR1341): fn, arg, tier

test_that("every row of the card table names a real argument of the card", {
  skip_if_not_installed("ggsurvfit")
  tab <- utils::read.csv(system.file("spec", "arg_tiers.csv", package = "tflspec"),
                         colClasses = "character")
  expect_identical(names(tab), c("fn", "arg", "tier"))
  expect_true(all(tab$tier %in% c("key", "usual", "other")))
  expect_false(anyDuplicated(paste(tab$fn, tab$arg)) > 0L)
  for (fn in unique(tab$fn)) {
    expect_false(is.null(tfl_schema(fn)), info = fn)
    d <- tfl_arg_defs(fn = fn)
    bad <- setdiff(tab$arg[tab$fn == fn], d$name)
    expect_identical(bad, character(), info = fn)
  }
})

test_that("a card in the table shows its listed arguments; the rest are folded", {
  skip_if_not_installed("ggsurvfit")
  tab <- utils::read.csv(system.file("spec", "arg_tiers.csv", package = "tflspec"),
                         colClasses = "character")
  for (fn in unique(tab$fn)) {
    d <- tfl_arg_defs(fn = fn)
    listed <- tab$arg[tab$fn == fn]
    shown <- d$name[d$tier == "key"]
    # (a tier written in schema.yml wins: none of these cards writes key)
    expect_setequal(shown, setdiff(listed, d$name[d$tier == "required"]))
  }
  # a card not in the table keeps its visible: / main: keys
  expect_true("key" %in% tfl_arg_defs(fn = "plan_paginate_rows")$tier)
  st <- tfl_arg_defs(fn = "plan_style")
  expect_setequal(st$name[st$tier == "key"], c("align_count_pct", "font_size_half_points"))
})
