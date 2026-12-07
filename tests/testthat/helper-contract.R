# The contract of the lookup functions (issue #1075, step 0): one fixed
# set of inputs and what each gives today.  data-raw/contract/build.R saves
# every item to tests/testthat/fixtures/contract/<name>.rds; test-contract.R
# compares today's output with it.  Both read the items from here, so the
# set is written once.
#
# An item is `run` (a function giving the value) and `deps` (the packages
# whose installed version its output depends on; "schema_pkgs" is every
# package a schema entry names, "ggplot2" ... ).  An item with no deps
# depends on tflspec's own files and rtfreporter (pinned by Remotes) only.

# the outcome of a call that may stop: the value, or the message
contract_outcome <- function(expr) {
  tryCatch(list(ok = TRUE, value = expr),
           error = function(e) list(ok = FALSE, message = conditionMessage(e)))
}

# the packages a schema entry names, other than rtfreporter and tflspec
contract_schema_pkgs <- function() {
  s <- tfl_schema()
  p <- unlist(lapply(s, function(e) if (is.list(e)) e[["package"]]))
  sort(setdiff(unique(as.character(p)), c("rtfreporter", "tflspec")))
}

# the installed version as text, NA when not installed
contract_version <- function(pkg) {
  if (identical(pkg, "R")) return(as.character(getRversion()))
  tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NA_character_)
}

# the packages versions.csv records
contract_version_pkgs <- function() {
  unique(c("R", "rtfreporter", "ggplot2", "cards", "cardx", "survival",
           contract_schema_pkgs()))
}

# The fixed functions of the schema items (only these: a whole-table
# snapshot would fail on every schema argument added on purpose)
contract_schema_fns <- c("plan_cells", "plan_sort", "plan_labels", "rtf_page",
                         "rtf_tables", "plan_paginate_group")

# tfl_schema() whole (the NULL form): the fixed functions' entries as it
# gives them, and their places in its order
contract_schema_whole <- function() {
  s <- tfl_schema()
  list(at = match(contract_schema_fns, names(s)), entries = s[contract_schema_fns])
}

contract_items <- function() {
  it <- function(run, deps = character()) list(run = run, deps = deps)
  no_pkg <- "notapkgxyz"
  list(
    # 1. tfl_schema(fn), whole entries
    schema_plan_cells = it(function() tfl_schema("plan_cells")),
    schema_plan_sort = it(function() tfl_schema("plan_sort")),
    schema_plan_labels = it(function() tfl_schema("plan_labels")),
    schema_rtf_page = it(function() tfl_schema("rtf_page")),
    schema_rtf_tables = it(function() tfl_schema("rtf_tables")),
    schema_plan_paginate_group = it(function() tfl_schema("plan_paginate_group")),
    # 2. tfl_schema() whole (the NULL form), the fixed functions' entries
    schema_whole = it(contract_schema_whole),
    # 3. tfl_schema_help()
    help_rtf_page_orientation = it(function() tfl_schema_help("rtf_page", "orientation")),
    help_plan_cells_stats = it(function() tfl_schema_help("plan_cells", "stats")),
    # 4. tfl_arg_defs(): the data frame with its attributes
    argdefs_analysis = it(function() tfl_arg_defs(fn = "analysis")),
    argdefs_data = it(function() tfl_arg_defs(fn = "data")),
    argdefs_plan_cells = it(function() tfl_arg_defs(fn = "plan_cells")),
    argdefs_rtf_page = it(function() tfl_arg_defs(fn = "rtf_page")),
    argdefs_plan_labels = it(function() tfl_arg_defs(fn = "plan_labels")),
    argdefs_tpl_summary = it(function() tfl_arg_defs(template = "tflspec_v1/tflspec_summary")),
    # 5. tfl_fn_defs(): first_arg_name reads the installed formals
    fndefs_data = it(function() tfl_fn_defs("data")),
    fndefs_analysis = it(function() tfl_fn_defs("analysis"), c("cards", "cardx")),
    fndefs_all = it(function() {
      d <- tfl_fn_defs()
      d[d$fn %in% contract_schema_fns, , drop = FALSE]
    }),
    # 6. the ARD catalog and the arguments of a function / model
    ard_functions_all = it(function() tfl_ard_functions(installed = FALSE), c("cards", "cardx")),
    ard_args_continuous = it(function() tfl_ard_args("cards::ard_continuous"), "cards"),
    ard_args_categorical = it(function() tfl_ard_args("cards::ard_categorical"), "cards"),
    model_args_lm = it(function() tfl_ard_model_args("lm", "stats")),
    model_args_survfit = it(function() tfl_ard_model_args("survfit", "survival"), "survival"),
    # 7. the figure types' arguments
    figschema_km = it(function() tfl_fig_schema("km")),
    figschema_waterfall = it(function() tfl_fig_schema("waterfall")),
    figschema_all = it(function() {
      d <- tfl_fig_schema()
      d[d$type %in% c("km", "waterfall"), , drop = FALSE]
    }),
    # 8. errors and edge cases, as they are today
    err_argdefs_none = it(function() contract_outcome(tfl_arg_defs())),
    schema_no_such_fn = it(function() contract_outcome(tfl_schema("no_such_fn"))),
    err_argdefs_no_pkg = it(function() contract_outcome(tfl_arg_defs(fn = paste0(no_pkg, "::foo")))),
    err_ard_args_no_pkg = it(function() contract_outcome(tfl_ard_args(paste0(no_pkg, "::ard_foo"))))
  )
}

# The value of one item, with the options that change a catalog or the
# series folders unset (the series tflspec ships is the one searched).
contract_value <- function(name) {
  old <- options(tflspec.ard_functions = NULL, tflspec.ard_args = NULL,
                 tflspec.ard_model_args = NULL, tflspec.ard_passed_args = NULL,
                 tflspec.series_dir = system.file("series", package = "tflspec"))
  on.exit(options(old), add = TRUE)
  contract_items()[[name]]$run()
}

# the packages an item depends on, "schema_pkgs" spelled out
contract_item_deps <- function(name) {
  d <- contract_items()[[name]]$deps
  unique(c(setdiff(d, "schema_pkgs"), if ("schema_pkgs" %in% d) contract_schema_pkgs()))
}
