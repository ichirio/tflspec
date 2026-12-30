# A report's own definition of a variable wins over the study's code list of the
# same name (spec 2-3-11-4, 1-10-16-1): the order of the ARD's levels, of the
# printed columns and rows, and the printed text.  The study has TRT01A and
# RACE lists in defaults.yml in another order than the data and with other
# labels ("Study ..."), so a list taken from the study shows in the text.  Each
# way a report can define the variable is one test, for a table, a listing and a
# figure where the way exists there.  Fictional data only: the package's adsl
# (arms Drug X, Control; the data's own order Drug X then Control, RACE
# alphabetical).

scn_arms <- c("Drug X", "Control")
scn_race <- c("ASIAN", "BLACK OR AFRICAN AMERICAN", "OTHER", "WHITE")

# the study: adsl, the series, the study's lists (arms and races in an order
# that is not the data's, labels that start with "Study")
scn_study <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- file.path(tempfile("scn"), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "SCN-1"))
  copy_series_templates(d, series = "tflspec_v1")
  writeLines(c("codelists:",
               "  TRT01A:",
               "    - {value: Control, label: Study Comparator}",
               "    - {value: Drug X, label: Study Active}",
               "  RACE:",
               "    - {value: WHITE, label: Study White}",
               "    - {value: OTHER, label: Study Other}",
               "    - {value: BLACK OR AFRICAN AMERICAN, label: Study Black}",
               "    - {value: ASIAN, label: Study Asian}"),
             file.path(d, "spec", "defaults.yml"))
  writeLines(c("outputs:", "  - id: T-1", "    kind: table", "    label: A report"), file.path(d, "spec", "toc.yml"))
  d
}

scn_write <- function(d, id, lines) writeLines(lines, file.path(d, "spec", "outputs", paste0(id, ".yml")))

# the table of race by arm, written by hand; `codelists`: lines for the report's
# `codelists:`, `levels`: the data row's `levels:` map
scn_table <- function(d, codelists = NULL, levels = NULL) {
  scn_write(d, "T-1", c(
    "spec_version: 3", "id: T-1", "kind: table", "label: Race by arm",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
    "data:", paste0("  - {id: adsl_sub, from: ADSL, population: SAF", if (length(levels)) paste0(", levels: ", levels), "}"),
    if (length(codelists)) c("codelists:", paste0("  ", codelists)),
    "analysis:",
    "  - {id: BIGN, method: cards::ard_tabulate, data: adsl_sub, variables: [TRT01A]}",
    "  - {id: CAT, method: cards::ard_tabulate, data: adsl_sub, by: [TRT01A], variables: [RACE]}",
    "content:",
    "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
    "  - plan_cells: {categorical: '{n}'}"))
}

# the same table made by the template t_summary, `value_labels` written in the report
scn_summary <- function(d, value_labels) {
  scn_write(d, "T-1", c(
    "spec_version: 3", "id: T-1", "kind: table", "label: Race by arm",
    "template:", "  name: tflspec_v1/t_summary", "  from: ADSL", "  population: SAF", "  by: [TRT01A]",
    "  categorical: [RACE]", "  value_labels:", paste0("    ", value_labels)))
}

# a listing of the subjects sorted by arm and race
scn_listing <- function(d, codelists = NULL, levels = NULL) {
  scn_write(d, "L-1", c(
    "spec_version: 3", "id: L-1", "kind: listing", "label: Subjects",
    "template:", "  name: tflspec_v1/l_records", "  from: ADSL", "  population: SAF",
    "  columns: [{vars: [USUBJID]}, {vars: [TRT01A]}, {vars: [RACE]}]", "  sort: [TRT01A, RACE, USUBJID]",
    if (length(levels)) c("data:", paste0("  - {id: lst_sub, levels: ", levels, "}")),
    if (length(codelists)) c("codelists:", paste0("  ", codelists))))
}

# a box plot of the age by race, drawn from the data; `analysis`: the report has
# an analysis of its own too, which does not read RACE
scn_figure <- function(d, codelists = NULL, levels = NULL, analysis = FALSE) {
  scn_write(d, "F-1", c(
    "spec_version: 3", "id: F-1", "kind: figure", "label: Age by race",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
    "data:", paste0("  - {id: adsl_sub, from: ADSL, population: SAF", if (length(levels)) paste0(", levels: ", levels), "}"),
    if (length(codelists)) c("codelists:", paste0("  ", codelists)),
    if (analysis) c("analysis:", "  - {id: CONT, method: cards::ard_summary, data: adsl_sub, by: [TRT01A], variables: [AGE]}"),
    "content:",
    "  - ggplot: {data: adsl_sub, mapping: {x: RACE, y: AGE}}",
    "  - geom_boxplot: {}"))
}

# a report's printed text: the RTF without its control words, cells and rows kept
scn_text <- function(file) {
  x <- paste(readLines(file, warn = FALSE), collapse = "\n")
  x <- gsub("\\\\cell\\b", " | ", x)
  x <- gsub("\\\\(row|par|line|page)\\b", "\n", x)
  x <- gsub("\\\\[a-zA-Z]+-?[0-9]* ?", "", x)
  gsub("[{}]", "", x)
}

# the strings of `x`, in the order they first appear in `text` (a string that is
# not there is left out)
scn_order <- function(text, x) {
  at <- vapply(x, function(s) regexpr(s, text, fixed = TRUE)[[1L]], 0L)
  x[order(at)][sort(at) > 0L]
}

# the table's ARD levels (columns, rows, in the order the ARD has them) and its printed text
scn_run <- function(d, id = "T-1") {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, d, output_id = id, save = FALSE)))
  ard <- ard[ard$output_id %in% id, , drop = FALSE]
  lv <- function(x) unique(unlist(lapply(x, as.character)))
  cols <- lv(ard$group1_level)
  rows <- lv(ard$variable_level[ard$variable %in% "RACE"])
  f <- suppressWarnings(suppressMessages(tfl_run_output(id, d)))
  list(cols = cols, rows = rows, text = scn_text(f))
}

# a listing's records (the columns' levels, the rows in the order printed) and text
scn_run_listing <- function(d, id = "L-1") {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_outputs(d)[[id]], st)
  recs <- as.data.frame(tflspec:::.listing_data_of(ro, st, d))
  f <- suppressWarnings(suppressMessages(tfl_run_output(id, d)))
  list(recs = recs, text = scn_text(f))
}

# a figure's x axis: the order of the races and the text the axis prints
scn_run_figure <- function(d, id = "F-1") {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(d)
  p <- suppressWarnings(suppressMessages(tflspec:::.output_build_content(tfl_read_outputs(d)[[id]], st)))
  b <- ggplot2::ggplot_build(p)
  x <- b$layout$panel_params[[1L]]$x
  list(levels = as.character(x$get_breaks()), labels = as.character(x$get_labels()))
}

# the data's own order, for the reader of a failure
test_that("the sample data: arms Drug X then Control, races alphabetical, none of the study's labels", {
  expect_identical(unique(stats::na.omit(as.character(tflspec::adsl$TRT01A[order(tflspec::adsl$TRT01AN)]))), scn_arms)
  expect_identical(sort(unique(tflspec::adsl$RACE)), scn_race)
})

# ---- 1. the report's `codelists:`, a whole list of its own ------------------

own_arms <- c("    - {value: Drug X, label: Own Active}", "    - {value: Control, label: Own Comparator}")
own_race <- c("    - {value: OTHER, label: Own Other}", "    - {value: WHITE, label: Own White}",
              "    - {value: ASIAN, label: Own Asian}", "    - {value: BLACK OR AFRICAN AMERICAN, label: Own Black}")
# (not the data's order, not the study's)
own_order <- c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN")

test_that("a report's own codelists: a table takes its order and its labels, not the study's", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_table(d, c("TRT01A:", own_arms, "RACE:", own_race))
  r <- scn_run(d)
  expect_identical(r$cols, scn_arms)
  expect_identical(r$rows, c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
  expect_identical(scn_order(r$text, c("Own Active", "Own Comparator")), c("Own Active", "Own Comparator"))
  expect_identical(scn_order(r$text, c("Own Other", "Own White", "Own Asian", "Own Black")),
                   c("Own Other", "Own White", "Own Asian", "Own Black"))
  expect_false(grepl("Study", r$text, fixed = TRUE))
})

test_that("a report's own codelists: a listing sorts by it and prints the data's values", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_listing(d, c("TRT01A:", own_arms, "RACE:", own_race))
  r <- scn_run_listing(d)
  expect_identical(levels(r$recs$TRT01A), scn_arms)
  expect_identical(levels(r$recs$RACE), c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
  expect_identical(unique(as.character(r$recs$TRT01A)), scn_arms)
  expect_false(grepl("Study", r$text, fixed = TRUE))
})

test_that("a report's own codelists: a figure's axis takes its order", {
  skip_if_not_installed("ggplot2")
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  for (analysis in c(FALSE, TRUE)) {
    scn_figure(d, c("RACE:", own_race), analysis = analysis)
    r <- scn_run_figure(d)
    expect_identical(r$levels, own_order)
    expect_false(any(grepl("Study", r$labels, fixed = TRUE)))
  }
})

# ---- 2. a reference with codes: {list: X, codes: [...]} -----------------------

test_that("a report's {list:, codes:}: the codes' order wins, the labels are the study's", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_table(d, c("TRT01A: {list: TRT01A, codes: [Drug X, Control]}",
                 "RACE: {list: RACE, codes: [ASIAN, OTHER, WHITE, BLACK OR AFRICAN AMERICAN]}"))
  r <- scn_run(d)
  expect_identical(r$cols, scn_arms)
  expect_identical(r$rows, c("ASIAN", "OTHER", "WHITE", "BLACK OR AFRICAN AMERICAN"))
  expect_identical(scn_order(r$text, c("Study Active", "Study Comparator")), c("Study Active", "Study Comparator"))
  expect_identical(scn_order(r$text, c("Study Asian", "Study Other", "Study White", "Study Black")),
                   c("Study Asian", "Study Other", "Study White", "Study Black"))
})

test_that("a report's {list:, codes:}: a listing sorts by the codes' order", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_listing(d, c("TRT01A: {list: TRT01A, codes: [Drug X, Control]}",
                   "RACE: {list: RACE, codes: [ASIAN, OTHER, WHITE, BLACK OR AFRICAN AMERICAN]}"))
  r <- scn_run_listing(d)
  expect_identical(levels(r$recs$TRT01A), scn_arms)
  expect_identical(levels(r$recs$RACE), c("ASIAN", "OTHER", "WHITE", "BLACK OR AFRICAN AMERICAN"))
})

test_that("a report's {list:, codes:}: a figure's axis takes the codes' order", {
  skip_if_not_installed("ggplot2")
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_figure(d, "RACE: {list: RACE, codes: [OTHER, WHITE, ASIAN, BLACK OR AFRICAN AMERICAN]}")
  expect_identical(scn_run_figure(d)$levels, own_order)
})

# ---- 3. a list of codes only --------------------------------------------------
# A code with no label is its own label (the loader gives it label = value), so
# the codes print as they are; the study's labels are not used for them.

test_that("a report's list of codes only: its order, the codes printed, not the study's labels", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_table(d, c("TRT01A: [Drug X, Control]", "RACE: [OTHER, WHITE, ASIAN, BLACK OR AFRICAN AMERICAN]"))
  r <- scn_run(d)
  expect_identical(r$cols, scn_arms)
  expect_identical(r$rows, c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
  expect_identical(scn_order(r$text, scn_arms), scn_arms)
  expect_identical(scn_order(r$text, c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN")),
                   c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
  expect_false(grepl("Study", r$text, fixed = TRUE))
})

test_that("a report's list of codes only: a listing sorts by it", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_listing(d, c("TRT01A: [Drug X, Control]", "RACE: [OTHER, WHITE, ASIAN, BLACK OR AFRICAN AMERICAN]"))
  r <- scn_run_listing(d)
  expect_identical(levels(r$recs$TRT01A), scn_arms)
  expect_identical(levels(r$recs$RACE), c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
})

test_that("a report's list of codes only: a figure's axis takes its order, codes printed", {
  skip_if_not_installed("ggplot2")
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_figure(d, "RACE: [OTHER, WHITE, ASIAN, BLACK OR AFRICAN AMERICAN]")
  r <- scn_run_figure(d)
  expect_identical(r$levels, own_order)
  expect_false(any(grepl("Study", r$labels, fixed = TRUE)))
})

# ---- 4. a data row's `levels:` --------------------------------------------------
# (1-10-16-1: the order alone; no label, so the codes print)

lv_map <- "{TRT01A: [Drug X, Control], RACE: [OTHER, WHITE, ASIAN, BLACK OR AFRICAN AMERICAN]}"

test_that("a data row's levels: a table takes its order, the codes are printed, not the study's labels", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_table(d, levels = lv_map)
  r <- scn_run(d)
  expect_identical(r$cols, scn_arms)
  expect_identical(r$rows, c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
  expect_identical(scn_order(r$text, c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN")),
                   c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
  expect_false(grepl("Study", r$text, fixed = TRUE))
})

test_that("a data row's levels: a listing sorts by it", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_listing(d, levels = lv_map)
  r <- scn_run_listing(d)
  expect_identical(levels(r$recs$TRT01A), scn_arms)
  expect_identical(levels(r$recs$RACE), c("OTHER", "WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN"))
  expect_false(grepl("Study", r$text, fixed = TRUE))
})

test_that("a data row's levels: a figure's axis takes its order, codes printed", {
  skip_if_not_installed("ggplot2")
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_figure(d, levels = "{RACE: [OTHER, WHITE, ASIAN, BLACK OR AFRICAN AMERICAN]}")
  r <- scn_run_figure(d)
  expect_identical(r$levels, own_order)
  expect_false(any(grepl("Study", r$labels, fixed = TRUE)))
})

# ---- 5. a template's value_labels written in the report ---------------------------
# The text is the report's (not the study's); value_labels says nothing of the
# order, so the order is the study's list's once the study's list is applied by
# name (SR1546: Control, then Drug X; the races as the study lists them).

vl <- c("TRT01A: {Drug X: Report Active, Control: Report Comparator}",
        "RACE: {WHITE: Report White, OTHER: Report Other, BLACK OR AFRICAN AMERICAN: Report Black, ASIAN: Report Asian}")

test_that("a report's value_labels: its text is printed, not the study's labels", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_summary(d, vl)
  r <- scn_run(d)
  expect_true(all(vapply(c("Report Active", "Report Comparator", "Report White", "Report Other", "Report Black", "Report Asian"),
                         grepl, NA, x = r$text, fixed = TRUE)))
  expect_false(grepl("Study", r$text, fixed = TRUE))
  # the ARD holds the codes, never the labels
  expect_true(all(r$cols %in% scn_arms))
})

test_that("a report's value_labels: the order is the study's list's", {
  d <- scn_study()
  on.exit(unlink(dirname(d), recursive = TRUE))
  scn_summary(d, vl)
  r <- scn_run(d)
  expect_identical(r$cols, c("Control", "Drug X"))
  expect_identical(r$rows, c("WHITE", "OTHER", "BLACK OR AFRICAN AMERICAN", "ASIAN"))
  expect_identical(scn_order(r$text, c("Report Active", "Report Comparator")), c("Report Comparator", "Report Active"))
})
