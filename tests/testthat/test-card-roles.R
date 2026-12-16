# A card found by what the definitions say of it (R/card_roles.R, #1180):
# the editor of its arguments (schema.yml), a kind's creators (kinds.yml)

test_that("each editor the code reads a card by is one function's", {
  for (ed in c("roles", "cells", "digits", "levels", "header_lines")) {
    expect_length(.card_editor_fns(ed), 1L)
  }
  expect_identical(.card_editor_fns("roles"), "table_plan")
  expect_identical(.card_editor_fns("header_lines"), "plan_col_header")
  expect_identical(.card_editor_fns("no_such_editor"), character())
})

test_that("a kind's head is its creator that makes no data; the data step is apart", {
  expect_identical(.card_head("table"), "table_plan")
  expect_identical(.card_head("listing"), "plan_listing")
  expect_true(.card_is_data_step("normalize_ard"))
  expect_false(.card_is_data_step("table_plan"))
  expect_true(.card_is_head("table_plan", "table"))
  expect_false(.card_is_head("plan_listing", "table"))
})

test_that("a card's function is compared as written; no function is no card", {
  expect_false(.card_is_head("rtfreporter::table_plan", "table"))
  expect_true(.card_has_editor(.schema_fn_name("rtfreporter::plan_cells"), "cells"))
  for (x in list(NULL, NA_character_, character(), c("table_plan", "plan_cells"))) {
    expect_false(.card_has_editor(x, "roles"))
    expect_false(.card_is_head(x, "table"))
    expect_false(.card_is_data_step(x))
  }
})

test_that("SR0925 SR0926 a card's role is a word of the closed list, read from the schema", {
  expect_identical(tflspec:::.card_role_fns("labels"), "plan_labels")
  expect_identical(tflspec:::.card_role_fns("total"), "plan_total")
  expect_identical(tflspec:::.card_role_fns("columns"), "plan_columns")
  expect_true(tflspec:::.card_has_role("plan_compare", "added_columns"))
  expect_false(tflspec:::.card_has_role("plan_cells", "stub"))
  roles <- unlist(lapply(yaml::read_yaml(system.file("spec", "schema.yml", package = "tflspec")),
                         function(e) if (is.list(e)) e$role))
  expect_true(all(roles %in% tflspec:::.card_roles))
  cache <- tflspec:::.card_cache
  old <- cache$roles
  on.exit(assign("roles", old, envir = cache), add = TRUE)
  cache$roles <- NULL
  local_mocked_bindings(.schema_all = function(figure = TRUE) list(plan_total = list(role = "totals")),
                        .package = "tflspec")
  expect_error(tflspec:::.card_role_fns("total"), "role \"totals\" is not one of labels, total")
})

test_that("SR0925 the row, hide, append, style and page cards are found by role", {
  expect_identical(tflspec:::.card_role_fns("row_groups"), "plan_row_group")
  expect_identical(sort(tflspec:::.card_role_fns("row_pages")),
                   c("plan_paginate_group", "plan_paginate_rows"))
  expect_true(tflspec:::.card_has_role("plan_append", "append"))
  expect_true(tflspec:::.card_has_role("plan_style", "style"))
  expect_true(tflspec:::.card_has_role("plan_hide", "hide"))
})

test_that("SR0934 SR0942 a card's merge is its definition's, else from its package and dots", {
  expect_identical(sort(tflspec:::.card_merge_fns("stack")),
                   c("plan_after", "plan_append", "plan_cell_style", "plan_filter", "plan_hide"))
  expect_identical(tflspec:::.card_merge("plan_labels"), "dots")
  expect_identical(tflspec:::.card_merge("plan_columns"), "args")
  expect_identical(tflspec:::.card_merge("table_plan"), "whole")
  expect_identical(tflspec:::.card_merge("labs"), "whole")
  cache <- tflspec:::.card_cache
  old <- cache$merges
  on.exit(assign("merges", old, envir = cache), add = TRUE)
  cache$merges <- NULL
  local_mocked_bindings(.schema_all = function(figure = TRUE) list(plan_hide = list(merge = "append")),
                        .package = "tflspec")
  expect_error(tflspec:::.card_merge("plan_hide"), "merge \"append\" is not one of stack, dots, args, whole")
})
