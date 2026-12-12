# The function dictionary's lookups are kept once built (tflspec#1075): the
# kept entry is the one built afresh, and what it is built from besides the
# files (the figure catalog, the options) starts a new store.

test_that("a kept schema entry is the entry built afresh", {
  for (fn in c("plan_cells", "plan_sort", "geom_line", "ggplot", "scale_colour_brewer",
               "ard_summary", "ggsurvfit")) {
    first <- tfl_schema(fn)
    expect_identical(tfl_schema(fn), first)
    expect_identical(first, tflspec:::.schema_entry(fn))
  }
})

test_that("a function no one has is not kept", {
  expect_null(tfl_schema("no_such_function_1075"))
  expect_false(exists("no_such_function_1075", envir = tflspec:::.schema_cache$entries,
                      inherits = FALSE))
})

test_that("a change to the figure catalog or an option starts a new store", {
  tfl_schema("geom_line")
  store <- tflspec:::.schema_cache$entries
  expect_true(exists("geom_line", envir = store, inherits = FALSE))
  reg <- tflspec:::.fig_registry
  old <- reg$version
  on.exit(assign("version", old, envir = reg), add = TRUE)
  assign("version", (if (is.null(old)) 0L else old) + 1000L, envir = reg)
  tfl_schema("plan_cells")
  expect_false(identical(tflspec:::.schema_cache$entries, store))
  expect_false(exists("geom_line", envir = tflspec:::.schema_cache$entries, inherits = FALSE))
  store <- tflspec:::.schema_cache$entries
  old_opt <- options(tflspec.ggplot2_version = "3.5")
  on.exit(options(old_opt), add = TRUE)
  tfl_schema("plan_cells")
  expect_false(identical(tflspec:::.schema_cache$entries, store))
})

test_that("the built-in ARD files are read once; a company's rows stay live", {
  store <- tflspec:::.ard_catalog_store
  tfl_ard_args("cards::ard_summary")
  expect_true(exists("args.csv", envir = store, inherits = FALSE))
  kept <- get("args.csv", envir = store)
  tfl_ard_args("cards::ard_summary")
  expect_identical(get("args.csv", envir = store), kept)
  before <- tfl_ard_functions()
  old <- options(tflspec.ard_functions = data.frame(
    call = "cards::ard_summary", category = "Own", label = "Our summary", description = "Ours.",
    stringsAsFactors = FALSE))
  on.exit(options(old), add = TRUE)
  now <- tfl_ard_functions()
  expect_identical(now$label[now$call == "cards::ard_summary"], "Our summary")
  options(old)
  expect_identical(tfl_ard_functions(), before)
})
