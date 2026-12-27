# The table rules (T01 T02 T04 T09) judge a report by what its program has,
# not by the sheet cells alone: the nested calls of an item (`ards`), the rows
# its conditions make, the names a post names, the table_plan() a sheet cell
# cannot hold (`content_more`).  Each rule: an ordinary report that gives no
# finding, and the report with its real fault beside it.

.frr_rules <- function(s, ..., rules = c("T01", "T02", "T04", "T09")) {
  r <- tfl_review_spec(s$spec, s$ard, s$listings, rules = rules, ...)
  r[r$rule %in% rules, c("output_id", "rule", "row", "field"), drop = FALSE]
}

test_that("the small study gives none of the four rules, and a column key no analysis has gives T01", {
  s <- .rv_study()
  expect_identical(nrow(.frr_rules(s)), 0L)
  s$spec$tables$cols[1] <- "TRT01A | NOSUCH"
  r <- .frr_rules(s)
  expect_identical(r$rule, "T01")
  expect_identical(r$field, "cols")
})

test_that("T01: a column key a nested call of an item groups by is its group", {
  s <- .rv_study()
  s$ard$analyses$ards <- NULL
  s$ard$analyses$by[2] <- "TRT01A"
  s$spec$tables$rows[1] <- "group = variable | param = PARAM"
  expect_identical(.frr_rules(s)$rule, "T01")          # the fault: nothing groups by PARAM
  s$ard$ards <- data.frame(output_id = "T-1", analysis_id = "AGE", row = "1",
                           by = "TRT01A | PARAM", stringsAsFactors = FALSE)
  expect_identical(nrow(.frr_rules(s)), 0L)             # the calls group by it
})

test_that("T01: the column MEASURE the event-count helper adds is a column", {
  s <- .rv_study()
  s$spec$tables$cols[2] <- "TRT01A | MEASURE"
  expect_identical(.frr_rules(s, output_id = "T-2")$rule, "T01")
  s$ard$analyses$post <- c(NA, NA, NA, NA, "ard_event_count(data, adae_sub, \"Events\")")
  expect_identical(nrow(.frr_rules(s, output_id = "T-2")), 0L)
})

# 14.1.1's shape: an item that repeats over its condition rows, whose post
# names each row's id as the table's variable
.frr_conditions <- function(post = "dplyr::mutate(variable = .env$analysis_id)") {
  s <- .rv_study()
  df <- function(...) data.frame(..., stringsAsFactors = FALSE)
  s$ard$analyses <- rbind(s$ard$analyses[0, ], s$ard$analyses)
  s$ard$analyses[6, ] <- NA
  s$ard$analyses[6, c("output_id", "analysis_id", "method", "data", "by")] <-
    c("T-1", "EVT", "subjects", "adsl_sub", "TRT01A")
  s$ard$analyses$params <- c(rep(NA, 5), "where")
  s$ard$analyses$post <- c(rep(NA, 5), post)
  s$ard$conditions <- df(output_id = "T-1", analysis_id = "EVT", row = c("1", "2"),
                         row_analysis_id = c("FAS", "SAF"), where = c("FASFL == \"Y\"", "SAFFL == \"Y\""))
  s$spec$variables <- rbind(s$spec$variables,
                            df(output_id = "T-1", variable = c("FAS", "SAF"), label = c("Full analysis set", "Safety analysis set")))
  s
}

test_that("T02: a variables row for a condition's id is a variable when the post makes them so", {
  s <- .frr_conditions()
  expect_identical(nrow(.frr_rules(s, rules = "T02")), 0L)
  # the fault: a row for a variable no analysis has and no id names
  s$spec$variables <- rbind(s$spec$variables,
                            data.frame(output_id = "T-1", variable = "NOSUCH", label = "x", stringsAsFactors = FALSE))
  r <- .frr_rules(s, rules = "T02")
  expect_identical(r$row, "NOSUCH")
})

test_that("T02: without a post that names the ids, a row for such an id is still found", {
  s <- .frr_conditions(post = NA)
  expect_setequal(.frr_rules(s, rules = "T02")$row, c("FAS", "SAF"))
})

test_that("a post of the report's own R that renames or joins makes the rules say nothing", {
  s <- .frr_conditions(post = "dplyr::mutate(variable = paste0(variable, \"_x\"))")
  expect_identical(nrow(.frr_rules(s, rules = "T02")), 0L)
  s$spec$tables$cols[1] <- "NOSUCH"
  expect_identical(nrow(.frr_rules(s, rules = "T01")), 0L)
})

test_that("T04: the kinds of cells are no variables, a variable no analysis has is", {
  s <- .rv_study()
  df <- function(...) data.frame(..., stringsAsFactors = FALSE)
  s$spec$cells <- rbind(s$spec$cells,
                        df(output_id = "T-2", variable = c("hierarchical_count", "dichotomous", "mean_ci", "tabulate", "risk_diff"),
                           context = NA, row = NA, when = NA, template = "{n}", digits = NA, signif = NA, note = NA)[
                             , intersect(names(s$spec$cells), c("output_id", "variable", "context", "row", "when", "template", "digits", "signif", "note"))])
  expect_identical(nrow(.frr_rules(s, rules = "T04")), 0L)
  s$spec$cells <- rbind(s$spec$cells, s$spec$cells[nrow(s$spec$cells), ])
  s$spec$cells$variable[nrow(s$spec$cells)] <- "NOSUCH"
  r <- .frr_rules(s, rules = "T04")
  expect_identical(r$rule, "T04")
  expect_match(r$row, "NOSUCH")
})

test_that("T09: the table_plan() in content_more is the table's column key", {
  s <- .rv_study()
  s$spec$tables$cols[2] <- NA
  expect_identical(.frr_rules(s, rules = "T09")$rule, "T09")      # the fault: no key anywhere
  s$spec$tables$content_more <- c(NA, "- table_plan:\n    cols: TRT01A\n    rows:\n      group: variable\n")
  expect_identical(nrow(.frr_rules(s, rules = "T09")), 0L)
})

test_that(".review_kind_names() lists plan_cells' kinds and the methods", {
  k <- .review_kind_names()
  expect_true(all(c("continuous", "categorical", "hierarchical", "dichotomous", "missing",
                    "hierarchical_count", "mean_ci") %in% k))
})

test_that("T03: a continuous analysis asking `mean` does not excuse it in a categorical template", {
  s <- .rv_study()
  s$spec$cells <- rbind(.rv_study()$spec$cells, {
    z <- .rv_study()$spec$cells[1, ]; z[1, ] <- NA
    z$output_id <- "T-1"; z$variable <- "categorical"; z$row <- "Sex"; z$template <- "{n} ({mean})"; z })
  r <- tfl_review_spec(s$spec, s$ard, s$listings, rules = "T03")
  expect_true(any(grepl("mean", r$message[r$rule == "T03"])))
  s$spec$cells$template[nrow(s$spec$cells)] <- "{n} ({p})"
  expect_identical(nrow(tfl_review_spec(s$spec, s$ard, s$listings, rules = "T03")), 0L)
})

test_that("T09 and T10 say nothing for a table whose content is the report's own R code", {
  s <- .rv_study()
  s$spec$tables$cols[2] <- NA
  s$spec$cells <- s$spec$cells[!s$spec$cells$output_id %in% "T-2" & !is.na(s$spec$cells$output_id), ]
  expect_true(all(c("T09", "T10") %in% tfl_review_spec(s$spec, s$ard, s$listings)$rule))
  s$spec$report <- data.frame(output_id = "T-2", content_code = "table_plan(cols = TRT01A)",
                              stringsAsFactors = FALSE)
  r <- tfl_review_spec(s$spec, s$ard, s$listings, rules = c("T09", "T10"))
  expect_false(any(r$output_id %in% "T-2"))
})
