# Moved out of tests/testthat/test-tpl-shift.R (attic).

test_that("shift: worst_by gives a parameter its own order from the worst", {
  x <- tfl_template_expand("shift", list(population = "SAF",
                                         worst_by = list(HGB = c("LOW", "HIGH", "NORMAL"))))
  code <- as.character(x$ard$analysis_data[[2L]]$code)
  expect_match(code, 'PARAMCD == "HGB" ~ match(ANRIND, c("LOW", "HIGH", "NORMAL"))', fixed = TRUE)
  expect_match(code, 'TRUE ~ match(ANRIND, c("HIGH", "LOW", "NORMAL"))', fixed = TRUE)
  # a text of the order, as a sheet holds it
  y <- tfl_template_expand("shift", list(population = "SAF", worst_by = list(HGB = "LOW, HIGH, NORMAL")))
  expect_identical(as.character(y$ard$analysis_data[[2L]]$code), code)
  # run on the records: a subject both LOW and HIGH for HGB is LOW, for ALT HIGH
  skip_if_not_installed("dplyr")
  lb <- data.frame(USUBJID = c("S1", "S1", "S1", "S1"), PARAMCD = c("HGB", "HGB", "ALT", "ALT"),
                   ABLFL = "", ANRIND = c("HIGH", "LOW", "LOW", "HIGH"), BNRIND = "NORMAL",
                   stringsAsFactors = FALSE)
  d <- local({
    adlb <- lb
    adsl_sub <- data.frame(USUBJID = "S1", TRT01A = "A")
    eval(parse(text = code))
  })
  w <- d[d$BNRIND != "Total", ]
  expect_identical(w$ANRIND[w$PARAMCD == "HGB"], "LOW")
  expect_identical(w$ANRIND[w$PARAMCD == "ALT"], "HIGH")
  # percent_of total needs a subject once a parameter
  expect_error(tfl_template_expand("shift", list(population = "SAF", worst = NULL,
                                                 percent_of = "total")), "give `worst`")
})

test_that("shift: the rows are the code list's codes, Missing and Total last; the labels are plan_labels()", {
  rows <- function(...) lapply(list(...), function(v) list(value = v[1L], label = v[2L]))
  lv <- function(cl, ...) {
    x <- tfl_template_expand("shift", list(population = "SAF", ...), codelists = cl)
    Filter(function(it) it$fn == "plan_levels", x$content)[[1L]]$args
  }
  cl <- rows(c("LOW", "Low"), c("NORMAL", "Normal"), c("HIGH", "High"))
  # codes in `levels`, codes in the ARD: the plan's values are the codes
  # (no Missing row by default: a subject with no baseline is left out)
  a0 <- lv(list(BNRIND = cl, ANRIND = cl))
  expect_identical(a0$BNRIND, c("LOW", "NORMAL", "HIGH", "Total"))
  a <- lv(list(BNRIND = cl, ANRIND = cl), missing_label = "Missing")
  expect_identical(a$BNRIND, c("LOW", "NORMAL", "HIGH", "Missing", "Total"))
  expect_identical(a$.label, c("LOW", "NORMAL", "HIGH"))
  # the labels are the plan's text of the codes, one plan_labels()
  x <- tfl_template_expand("shift", list(population = "SAF", missing_label = "Missing"),
                           codelists = list(BNRIND = cl, ANRIND = cl))
  pl <- Filter(function(it) it$fn == "plan_labels", x$content)
  expect_length(pl, 1L)
  expect_identical(pl[[1L]]$args$BNRIND, c(LOW = "Low", NORMAL = "Normal", HIGH = "High"))
  expect_identical(pl[[1L]]$args$ANRIND, c(LOW = "Low", NORMAL = "Normal", HIGH = "High"))
  # named codes (a program's `c(LOW = "Low")`) the same
  nm <- c(LOW = "Low", NORMAL = "Normal", HIGH = "High")
  expect_identical(lv(list(BNRIND = nm, ANRIND = nm), missing_label = "Missing")$BNRIND, a$BNRIND)
  # no code list: as they are; `levels` are codes
  expect_identical(lv(NULL, missing_label = "Missing")$BNRIND,
                   c("LOW", "NORMAL", "HIGH", "Missing", "Total"))
  expect_identical(lv(NULL)$BNRIND, c("LOW", "NORMAL", "HIGH", "Total"))
  y <- tfl_template_expand("shift", list(population = "SAF", levels = c("LOW", "NORMAL", "HIGH"),
                                         missing_label = "Missing"),
                           codelists = list(BNRIND = cl, ANRIND = cl))
  expect_identical(Filter(function(it) it$fn == "plan_levels", y$content)[[1L]]$args$BNRIND,
                   a$BNRIND)
})

test_that("shift: header_n = 'none' shows no N; page_by = FALSE shows the set's N (#630)", {
  sn_skip()
  d <- sn_study(withr::local_tempdir())
  p <- sn_report(d, list(header_n = "none"))
  pg <- suppressMessages(rtfreporter::plan_apply(p, "pages"))
  for (g in pg) expect_false(any(grepl("N=", sn_hdr1(g), fixed = TRUE)))
  # (one page of several parameters has no tested N, but the set's N is one an arm)
  p <- sn_report(d, list(page_by = FALSE))
  pg <- suppressMessages(rtfreporter::plan_apply(p, "pages"))
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  for (g in pg) {
    expect_identical(sn_hdr1(g)[-1L], sprintf("%s (N=%d)", c("Drug X", "Control"),
                                              c(sum(saf$TRT01A == "Drug X"),
                                                sum(saf$TRT01A == "Control"))))
  }
  # ("tested" is a page's parameter's N: without the page it stops, not no N)
  expect_error(suppressWarnings(sn_report(d, list(page_by = FALSE, header_n = "tested"))),
               "header_n = \"tested\" needs page_by", fixed = TRUE)
  pg <- suppressMessages(rtfreporter::plan_apply(sn_report(d, list(header_n = "none")), "pages"))
  expect_identical(names(pg), c("Parameter: ALT", "Parameter: AST"))
  expect_identical(sn_hdr1(pg[[1L]]), c("", "Drug X", "Control"))
  # the N's analysis is there only when it is shown: the set's BIGN (default,
  # with or without page_by), or the tested subjects' (only with page_by)
  x <- tfl_template_expand("lab_shift", list(population = "SAF", visit = "V", params = "ALT"))
  expect_identical(vapply(x$ard$analyses, `[[`, "", "id"), c("SHIFT", "BIGN"))
  expect_identical(x$ard$analyses[[2L]]$data, "adsl_sub")
  y <- tfl_template_expand("lab_shift", list(population = "SAF", visit = "V", params = "ALT",
                                             header_n = "none"))
  expect_length(y$ard$analyses, 1L)
  z <- tfl_template_expand("lab_shift", list(population = "SAF", visit = "V", params = "ALT",
                                             page_by = FALSE))
  expect_identical(vapply(z$ard$analyses, `[[`, "", "id"), c("SHIFT", "BIGN"))
  t1 <- tfl_template_expand("lab_shift", list(population = "SAF", visit = "V", params = "ALT",
                                              header_n = "tested"))
  expect_identical(vapply(t1$ard$analyses, `[[`, "", "id"), c("SHIFT", "SHIFT_N"))
  # (the tested N is a page's parameter's: without the page it stops, not no N)
  expect_error(tfl_template_expand("lab_shift", list(population = "SAF", visit = "V",
                                                     params = "ALT", header_n = "tested",
                                                     page_by = FALSE)),
               "lab_shift: header_n = \"tested\" needs page_by", fixed = TRUE)
  # FALSE and TRUE are not values: an error naming the values
  expect_error(tfl_template_expand("shift", list(population = "SAF", header_n = FALSE)),
               "\"set\".*\"tested\".*\"none\"")
  expect_error(tfl_template_expand("shift", list(population = "SAF", header_n = TRUE)),
               "\"set\".*\"tested\".*\"none\"")
  expect_error(tfl_template_expand("shift", list(population = "SAF", header_n = "x")),
               "\"set\".*\"tested\".*\"none\"")
})

test_that("shift, lab_shift: the default post_header is {col}, the expansion as before; the ARD is the same (#642)", {
  base <- list(population = "SAF", visit = "V", params = "ALT")
  for (nm in c("shift", "lab_shift")) {
    a <- if (nm == "shift") list(population = "SAF") else base
    x <- tfl_template_expand(nm, a)
    y <- tfl_template_expand(nm, c(a, list(post_header = "{col}")))
    z <- tfl_template_expand(nm, c(a, list(post_header = "Worst post-baseline [a]: {col}")))
    expect_identical(y, x, info = nm)
    h <- function(e) Filter(function(it) it$fn == "plan_col_header", e$content)[[1L]]$args$header
    expect_identical(h(x)[[3L]]$text, "{col}", info = nm)
    expect_identical(h(z)[[3L]]$text, "Worst post-baseline [a]: {col}", info = nm)
    # only that text differs
    expect_identical(z$ard, x$ard, info = nm)
    expect_identical(z$codelists, x$codelists, info = nm)
    h2 <- h(z)
    h2[[3L]]$text <- "{col}"
    expect_identical(h2, h(x), info = nm)
  }
})

test_that("shift: a where with | is its own argument of the filter (no brackets needed)", {
  w <- "ONTRTFL == \"Y\" | ABLFL == \"Y\""
  x <- tfl_template_expand("shift", list(population = "SAF", where = w))
  code <- strsplit(as.character(x$ard$analysis_data[[2L]]$code), "
", fixed = TRUE)[[1L]]
  f <- parse(text = sub(" [|]>$", "", grep("dplyr::filter(", code, fixed = TRUE, value = TRUE)))[[1L]]
  args <- as.list(f)[-1L]
  # (ABLFL, the post-baseline category, the baseline category -- a missing
  # baseline is out by default -- and the where)
  expect_length(args, 4L)
  expect_identical(deparse(args[[4L]]), w)
  # with a Missing row, no baseline filter: as before
  y <- tfl_template_expand("shift", list(population = "SAF", where = w, missing_label = "Missing"))
  code2 <- strsplit(as.character(y$ard$analysis_data[[2L]]$code), "
", fixed = TRUE)[[1L]]
  f2 <- parse(text = sub(" [|]>$", "", grep("dplyr::filter(", code2, fixed = TRUE, value = TRUE)))[[1L]]
  expect_length(as.list(f2)[-1L], 3L)
})

test_that("a heading of two lines: one header text with a line break, as the hierarchical tables write it", {
  two <- c("Line one", "Line two")
  code_of <- function(name, args) {
    x <- tfl_template_expand(name, c(list(population = "SAF"),
                                     if (name == "ae_overview") list(by = "TRT01A"), args))
    o <- spec_output("table", "T-1", data = x$data, content = x$content)
    suppressMessages(tfl_content_code(o, pipe = "|>"))
  }
  for (nm in c("ae_overview", "lab_abnormal", "orr", "shift")) {
    code <- code_of(nm, list(heading = two))
    expect_true(any(grepl("Line one\\nLine two", code, fixed = TRUE)), info = nm)
    # one line: its text, as before
    one <- code_of(nm, list(heading = "Only line"))
    expect_true(any(grepl("\"Only line\"", one, fixed = TRUE)), info = nm)
  }
  # orr's other layout
  expect_true(any(grepl("Line one\\nLine two", code_of("orr", list(heading = two, stat_layout = "cols")),
                        fixed = TRUE)))
  # the template's own heading line, none given: no text added
  expect_null(tflspec:::.tpl_lines(NULL))
  expect_identical(tflspec:::.tpl_lines(two), "Line one\nLine two")
})
