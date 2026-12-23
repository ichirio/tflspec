# BIGN's rows are the column headings' N, not the table's: tflspec takes
# them out of the table's ARD by analysis_id and hands their numbers to
# plan_col_header(values = ); rtfreporter reads no analysis_id (the user's
# rule 2026-11-21, rtfreporter#1103).  Every table made from an ARD, the
# same lines whichever way its spec was read.  Fictional numbers.

bs_ard <- function() {
  data.frame(
    analysis_id = c("BIGN", "BIGN", "BIGN", "S1", "S1"),
    variable = c("ARM", "ARM", "ARM", "SEX", "SEX"),
    variable_level = I(list("Drug A", "Drug A", "Drug B", "F", "F")),
    stat_name = c("n", "N", "n", "n", "p"),
    stat = I(list(12, 30, 18, 5, 0.4)),
    stringsAsFactors = FALSE)
}

bs_out <- function(header, values = NULL, labels = NULL, source = NULL) {
  o <- spec_output("table", "T-1", content = c(
    list(tfl_item("table_plan", list(cols = "ARM"))),
    if (!is.null(labels)) list(tfl_item("plan_labels", list(ARM = labels))),
    list(tfl_item("plan_col_header", c(list(header = header), if (!is.null(values)) list(values = values))))))
  if (!is.null(source)) o$data <- list(source = source)
  o
}

test_that("tfl_bign_values(): BIGN's n by group, one number with no group, NULL with none", {
  expect_identical(tfl_bign_values(bs_ard()), list(n = c(`Drug A` = 12, `Drug B` = 18)))
  one <- bs_ard()[1L, ]
  one$variable_level <- I(list(NULL))
  expect_identical(tfl_bign_values(one), list(n = 12))
  expect_null(tfl_bign_values(bs_ard()[4:5, ]))
  # an ARD with no analysis_id (a planner's own subset): nothing found, nothing changed
  bare <- bs_ard()[, -1L]
  expect_null(tfl_bign_values(bare))
  expect_identical(tfl_bign_drop(bare), bare)
  expect_identical(unique(tfl_bign_drop(bs_ard())$analysis_id), "S1")
})

test_that("tfl_bign_values(page = ): BIGN that carries no page key gives the table's N for every page", {
  # (a page for each parameter, the headings' N of the analysis set)
  expect_identical(tfl_bign_values(bs_ard(), page = "PARAMCD"), tfl_bign_values(bs_ard()))
  # (BIGN by the page's value: each page its own)
  per <- bs_ard()[1:2, ]
  per$group1 <- c("PARAMCD", "PARAMCD")
  per$group1_level <- I(list("ALT", "AST"))
  n <- tfl_bign_values(per, page = "PARAMCD")$n
  expect_true(is.function(n))
})

test_that("SR0134: a group with two different header Ns is an error; the same N twice, more groups, or no BIGN are not", {
  a <- bs_ard()
  a$output_id <- "T-1"
  again <- function(n) {
    d <- a[1L, ]
    d$stat <- I(list(n))
    rbind(a, d)
  }
  e <- tryCatch(tfl_bign_values(again(11)), error = conditionMessage)
  expect_match(e, "T-1", fixed = TRUE)
  expect_match(e, "Drug A", fixed = TRUE)
  expect_match(e, "12 and 11", fixed = TRUE)
  # the same number twice: no error
  expect_no_error(tfl_bign_values(again(12)))
  # the same group on other pages (a group column): not one group
  b <- again(11)
  b$group1 <- "PARAMCD"
  b$group1_level <- I(as.list(c(rep("ALT", nrow(a)), "HGB")))
  expect_no_error(tfl_bign_values(b))
  # two reports in one ARD, each its own N: two groups
  two <- again(11)
  two$output_id <- c(rep("T-1", nrow(a)), "T-2")
  expect_no_error(tfl_bign_values(two))
  # two variables with a value in common (TRT01A "Y", SAFFL "Y"): two groups
  v <- again(11)
  v$variable <- c(rep("ARM", nrow(a)), "SAFFL")
  expect_no_error(tfl_bign_values(v))
  # no BIGN: nothing to compare
  expect_null(tfl_bign_values(a[4:5, ]))
})

test_that("the n is named as the columns are: the labels of the table's column variable", {
  lab <- c(`Drug A` = "Drug A 10 mg")
  expect_identical(tfl_bign_values(bs_ard(), labels = lab), list(n = c(`Drug A 10 mg` = 12, `Drug B` = 18)))
  o <- bs_out("{col} (N={n})", labels = c(ARM = "Arm", lab))
  expect_identical(tflspec:::.bign_var(o$content), "ARM")
  expect_identical(tflspec:::.bign_labels(o$content, "ARM"), lab)
  expect_null(tflspec:::.bign_labels(o$content, "SEX"))
  # cols written with a bar: the first
  p <- list(tfl_item("table_plan", list(cols = "TRT01A | SEX")))
  expect_identical(tflspec:::.bign_var(p), "TRT01A")
})

test_that("a heading that says {n} and gives no values takes BIGN's", {
  expect_true(tflspec:::.bign_applies(bs_out("{col} (N={n})")))
  expect_false(tflspec:::.bign_applies(bs_out("{col}", source = "dataset")))
  it <- tflspec:::.bign_header_items(bs_out("{col} (N={n})")$content, list(n = 1))
  expect_true(attr(it, "used"))
  expect_identical(it[[2L]]$args$values, list(n = 1))
  # no {n}: untouched; values given: kept
  it <- tflspec:::.bign_header_items(bs_out("{col}")$content, list(n = 1))
  expect_false(attr(it, "used"))
  it <- tflspec:::.bign_header_items(bs_out("{col} {n:Drug A}", values = list(n = 5))$content, list(n = 1))
  expect_identical(it[[2L]]$args$values, list(n = 5))
})

test_that("the program's lines do what the run does", {
  lab <- c(`Drug A` = "Drug A 10 mg")
  code <- tflspec:::.bign_code("ard", labels = lab)
  # the study's helpers, not tflspec: the program runs without it (A10)
  expect_true(any(startsWith(code, "bign <- bign_values(ard, labels = ")))
  expect_true("ard <- bign_drop(ard)" %in% code)
  expect_false(any(grepl("tflspec", code, fixed = TRUE)))
  # run as the program runs it: after the study's helpers
  env <- new.env()
  eval(parse(text = tfl_helpers_code()), env)
  assign("ard", bs_ard(), envir = env)
  eval(parse(text = code), env)
  expect_identical(get("bign", env), tfl_bign_values(bs_ard(), labels = lab))
  expect_false(any(get("ard", env)$analysis_id %in% "BIGN"))
  # no heading reads it: only the drop
  expect_false(any(grepl("bign <-", tflspec:::.bign_code("ard", n = FALSE), fixed = TRUE)))
})

test_that("the content's code and the run take BIGN's n into the header", {
  o <- bs_out("{col} (N={n})", labels = c(`Drug A` = "Drug A 10 mg"))
  code <- tfl_content_code(o)
  expect_match(code[1L], "^# BIGN")
  expect_true(any(grepl("values = bign", code, fixed = TRUE)))
})

test_that("with data steps, the BIGN lines stand after them, just before the table, as the sheets' program writes them", {
  o <- bs_out("{col} (N={n})")
  o$data <- list(source = "ard", object = "ard",
                 steps = list(tfl_r("data <- data[data$variable != \"RACE\", ]")))
  o$content <- c(list(tfl_item("normalize_ard", list())), o$content)
  code <- tfl_content_code(o)
  i <- grep("^# BIGN", code)
  expect_length(i, 1L)
  expect_true(i > grep("RACE", code, fixed = TRUE))
  expect_identical(code[i + 2L], "data <- bign_drop(data)")
  expect_true(startsWith(code[i + 4L], "plan <-") || startsWith(code[i + 3L], "plan <-"))
})

test_that("a Total column's N: the groups' sum, under plan_total()'s heading", {
  # two groups and a Total (its default heading)
  expect_identical(tfl_bign_values(bs_ard(), total = "Total"),
                   list(n = c(`Drug A` = 12, `Drug B` = 18, Total = 30)))
  # no Total column: as before
  expect_identical(tfl_bign_values(bs_ard()), list(n = c(`Drug A` = 12, `Drug B` = 18)))
  # one unnamed number (no group): no Total to add
  one <- bs_ard()[1L, ]
  one$variable_level <- I(list(NULL))
  expect_identical(tfl_bign_values(one, total = "Total"), list(n = 12))
  # the reader: the last label and direction plan_total() gives
  tot <- function(...) tfl_item("plan_total", list(...))
  expect_null(tflspec:::.bign_total(bs_out("{col} (N={n})")$content))
  expect_identical(tflspec:::.bign_total(list(tot())), "Total")
  expect_identical(tflspec:::.bign_total(list(tot(label = "All Subjects"))), "All Subjects")
  expect_identical(tflspec:::.bign_total(list(tot(label = "A"), tot(position = "first"))), "A")
  expect_identical(tflspec:::.bign_total(list(tot(label = "A"), tot(label = "B"))), "B")
  expect_null(tflspec:::.bign_total(list(tot(direction = "rows"))))
  expect_identical(tflspec:::.bign_total(list(tot(direction = "both"))), "Total")
})

test_that("a custom Total heading: the program and the run give its N", {
  o <- bs_out("{col} (N={n})")
  o$content <- c(o$content, list(tfl_item("plan_total", list(label = "All Subjects"))))
  code <- tfl_content_code(o)
  expect_true(any(grepl("total = \"All Subjects\"", code, fixed = TRUE)))
  env <- study_env()
  assign("ard", bs_ard(), envir = env)
  assign("data", bs_ard(), envir = env)
  b <- grep("^bign <- ", code, value = TRUE)
  expect_length(b, 1L)
  eval(parse(text = b), env)
  expect_identical(get("bign", env),
                   list(n = c(`Drug A` = 12, `Drug B` = 18, `All Subjects` = 30)))
})

test_that("tfl_bign_values() and tfl_bign_drop() are the study helpers: one rule for the programs and tflspec", {
  env <- new.env()
  eval(parse(text = tfl_helpers_code()), env)
  lab <- c(`Drug A` = "Drug A 10 mg")
  for (a in list(bs_ard(), bs_ard()[4:5, ])) {
    expect_identical(env$bign_values(a), tfl_bign_values(a))
    expect_identical(env$bign_values(a, labels = lab, total = "Total"),
                     tfl_bign_values(a, labels = lab, total = "Total"))
    expect_identical(env$bign_drop(a), tfl_bign_drop(a))
  }
  # the helpers' header says what a program runs without
  expect_true(any(grepl("^bign_values <- function", tfl_helpers_code())))
  expect_true(any(grepl("^bign_drop <- function", tfl_helpers_code())))
})
