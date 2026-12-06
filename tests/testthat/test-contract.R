# The contract of the lookup functions (issue #1075, step 0): what the
# exported functions give today for a fixed set of inputs, saved by
# data-raw/contract/build.R in fixtures/contract/.  A refactor of how the
# argument dictionary is built or cached must leave every value, order,
# column class and attribute as it is; a change that is agreed is saved
# again with build.R (its header says how).  The inputs are in
# helper-contract.R.
#
# Each test says its kind: "always" (tflspec's own files and rtfreporter only)
# or "third-party" (the output reads another package's installed formals or
# functions: the test is skipped when that version is not the one recorded in
# fixtures/contract/versions.csv).

contract_fixture <- function(name) test_path("fixtures", "contract", paste0(name, ".rds"))

# skip when an installed version is not the one the fixtures were made with
contract_skip_other_versions <- function(pkgs) {
  v <- utils::read.csv(test_path("fixtures", "contract", "versions.csv"),
                       stringsAsFactors = FALSE)
  rec <- stats::setNames(as.character(v$version), v$package)
  for (p in pkgs) {
    was <- unname(rec[p])
    now <- contract_version(p)
    skip_if(!identical(now, was),
            sprintf("contract recorded with %s %s", p, if (is.na(was)) "(not installed)" else was))
  }
}

# today's output of an item identical to its fixture; a data frame: its
# names, column classes, row count and attributes (but row.names) first, so
# a failure says what moved
expect_contract <- function(name) {
  contract_skip_other_versions(contract_item_deps(name))
  f <- contract_fixture(name)
  expect_true(file.exists(f), info = paste(f, "is missing: run data-raw/contract/build.R"))
  was <- readRDS(f)
  now <- contract_value(name)
  if (is.data.frame(was) && is.data.frame(now)) {
    expect_identical(names(now), names(was), info = name)
    expect_identical(lapply(now, class), lapply(was, class), info = name)
    expect_identical(nrow(now), nrow(was), info = name)
    a <- function(x) {
      at <- attributes(x)
      at[setdiff(names(at), "row.names")]
    }
    expect_identical(a(now), a(was), info = name)
  }
  expect_identical(now, was, info = name)
}

# ---- 1. tfl_schema(fn): the whole entry -----------------------------------------

test_that("tfl_schema(plan_cells) is as recorded", {
  # always: the schema file and rtfreporter's formals
  expect_contract("schema_plan_cells")
})

test_that("tfl_schema(plan_sort), with dots, is as recorded", {
  # always: the schema file and rtfreporter's formals
  expect_contract("schema_plan_sort")
})

test_that("tfl_schema(plan_labels), with dots_map, is as recorded", {
  # always: the schema file and rtfreporter's formals
  expect_contract("schema_plan_labels")
})

test_that("tfl_schema(rtf_page) is as recorded", {
  # always: the schema file and rtfreporter's formals
  expect_contract("schema_rtf_page")
})

test_that("tfl_schema(rtf_tables) is as recorded", {
  # always: the schema file and rtfreporter's formals
  expect_contract("schema_rtf_tables")
})

test_that("tfl_schema(plan_paginate_group) is as recorded", {
  # always: the schema file and rtfreporter's formals
  expect_contract("schema_plan_paginate_group")
})

# ---- 2. tfl_schema(): the whole form ---------------------------------------------

test_that("tfl_schema() whole gives the fixed functions' entries as recorded", {
  # always: the schema file and rtfreporter (the fixed functions only, so an
  # argument added to another function on purpose does not fail it)
  expect_contract("schema_whole")
  # (the whole form is each single form without the formals it looks up)
  s <- tfl_schema()
  looked_up <- c("data_args", "formals", "required", "formal_defaults")
  for (f in contract_schema_fns) {
    one <- tfl_schema(f)
    expect_identical(s[[f]], one[setdiff(names(one), looked_up)], info = f)
  }
})

# ---- 3. tfl_schema_help() --------------------------------------------------------

test_that("tfl_schema_help() texts are as recorded", {
  # always: the schema file
  expect_contract("help_rtf_page_orientation")
  expect_contract("help_plan_cells_stats")
})

# ---- 4. tfl_arg_defs() ----------------------------------------------------------

test_that("tfl_arg_defs() of the row cards is as recorded", {
  # always: tflspec's own definitions (the "fn" attribute is a row of tfl_fn_defs())
  expect_contract("argdefs_analysis")
  expect_contract("argdefs_data")
})

test_that("tfl_arg_defs() of schema functions is as recorded", {
  # always: the schema file and rtfreporter's formals
  expect_contract("argdefs_plan_cells")
  expect_contract("argdefs_rtf_page")
  expect_contract("argdefs_plan_labels")
})

test_that("tfl_arg_defs() of a built-in template is as recorded", {
  # always: the template shipped in inst/series (the option of the series folders is set)
  expect_contract("argdefs_tpl_summary")
})

# ---- 5. tfl_fn_defs() -----------------------------------------------------------

test_that("tfl_fn_defs('data') is as recorded", {
  # always: the one data_row row, no package's formals
  expect_contract("fndefs_data")
})

test_that("tfl_fn_defs('analysis') is as recorded", {
  # third-party (cards, cardx): first_arg_name is the installed function's first formal
  expect_contract("fndefs_analysis")
})

test_that("tfl_fn_defs() whole gives the fixed functions' rows as recorded", {
  # always: the fixed functions are rtfreporter's (first_arg_name its formals)
  expect_contract("fndefs_all")
})

# ---- 6. the ARD catalog -----------------------------------------------------------

test_that("tfl_ard_functions(installed = FALSE) is as recorded", {
  # third-party (cards, cardx): the installed column, the functions they export, their help titles
  expect_contract("ard_functions_all")
})

test_that("tfl_ard_args() of cards' two old names is as recorded", {
  # third-party (cards): the function's own formals
  expect_contract("ard_args_continuous")
  expect_contract("ard_args_categorical")
})

test_that("tfl_ard_model_args() of lm is as recorded", {
  # always: stats' lm() formals (R's own, the R version is in versions.csv)
  expect_contract("model_args_lm")
})

test_that("tfl_ard_model_args() of survfit is as recorded", {
  # third-party (survival): survfit()'s and survfitKM()'s formals
  expect_contract("model_args_survfit")
})

# ---- 7. tfl_fig_schema() ----------------------------------------------------------

test_that("tfl_fig_schema() of a KM figure and of a waterfall is as recorded", {
  # always: the formals of tflspec's own tfl_fig_<type>() and its catalog
  expect_contract("figschema_km")
  expect_contract("figschema_waterfall")
})

test_that("tfl_fig_schema() whole gives a KM figure's and a waterfall's rows as recorded", {
  # always: the formals of tflspec's own tfl_fig_<type>() and its catalog
  expect_contract("figschema_all")
})

# ---- 8. errors and edge cases ------------------------------------------------------

test_that("tfl_arg_defs() with neither fn nor template says the same", {
  # always: tflspec's own message
  expect_contract("err_argdefs_none")
})

test_that("tfl_schema() of an unknown function is as recorded", {
  # always: no package exports it
  expect_contract("schema_no_such_fn")
})

test_that("a function of a package that is not installed gives what it gave", {
  # always: the package does not exist (the message or result as recorded)
  expect_contract("err_argdefs_no_pkg")
  expect_contract("err_ard_args_no_pkg")
})
